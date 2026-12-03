
module UpToDate (upToDate) where

import Data.IORef (IORef, newIORef, readIORef, modifyIORef')
import qualified Data.Map.Strict as Map
import Data.Maybe (isNothing, isJust)
import System.FilePath (takeExtension)
import System.IO.Unsafe (unsafePerformIO)

import Types
import Database

-- This module provides a single function which returns whether a
-- redo target needs to be rebuilt or if the target is up to date.
---------------------------------------------------------------------
-- Debug helpers:
---------------------------------------------------------------------
import Debug.Trace (trace)
--debug :: c -> String -> c
--debug a _ = a
debug :: c -> String -> c
debug = flip trace

---------------------------------------------------------------------
-- Functions checking if a target or its dependencies are up to date
---------------------------------------------------------------------
-- Top upToDate which should be called by redo-ifchange. Return true if a file is clean and does
-- not need to be built. Return false if a file is dirty and needs to be rebuilt. The stamp passed
-- is the one stored for the target when it was last built.
-- Note: target must be the absolute canonicalized path to the target.
upToDate :: Bool -> Maybe Stamp -> Key -> TempKey -> Target -> IO Bool
upToDate doDebug topLevelStamp key tempKey target = upToDate'' 0 doDebug topLevelStamp key tempKey target =<< storedTarget target

-- Up to date function for a dependency, which is known the way it is stored in the database.
-- Most dependencies have been checked before, and for those the stored name is all it takes
-- to find the verdict.
upToDate' :: Int -> Bool -> Maybe Stamp -> StoredTarget -> IO Bool
upToDate' level doDebug topLevelStamp stored = do
  verdict <- Map.lookup stored <$> readIORef verdicts
  case verdict of
    Just verdict' | not doDebug -> judge level topLevelStamp verdict'
    _ -> do target <- unstoredTarget stored
            let (key, tempKey) = getKeys target
            upToDate'' level doDebug topLevelStamp key tempKey target stored

-- What this process has already found out about a target. A verdict carries the key for
-- the target's session marks. A clean target also carries the path that stands for it on
-- disk, which is the target or its phony target.
data Verdict = Clean TempKey Target | Dirty TempKey

-- The verdicts reached so far by this process. The same dependency is usually reached through
-- many targets, and this saves going back to the database for it every time.
{-# NOINLINE verdicts #-}
verdicts :: IORef (Map.Map StoredTarget Verdict)
verdicts = unsafePerformIO $ newIORef Map.empty

-- Is a target with this verdict up to date? The verdict stands, but the target may have
-- been built since, and whether it was modified depends on the top level target.
judge :: Int -> Maybe Stamp -> Verdict -> IO Bool
judge level topLevelStamp verdict = do
  built <- isBuilt tempKey
  if built then return $ level == 0
  else case verdict of
    Dirty _ -> return False
    Clean _ existingTarget -> do
      targetStamp <- safeStampTarget existingTarget
      return $ isJust targetStamp && targetStamp <= topLevelStamp
  where tempKey = case verdict of
          Dirty key -> key
          Clean key _ -> key

-- Up to date function when the level and target keys are already known:
upToDate'' :: Int -> Bool -> Maybe Stamp -> Key -> TempKey -> Target -> StoredTarget -> IO Bool
upToDate'' level doDebug topLevelStamp key tempKey target stored = do
  return () `debug'` "=checking"
  verdict <- Map.lookup stored <$> readIORef verdicts
  case verdict of
    -- This process has checked the target before. Its verdict stands, but the target may have
    -- been built since, and whether it was modified depends on the top level target.
    Just (Dirty _) -> unlessBuilt (return False `debug'` "-dirty")
    Just (Clean _ existingTarget) -> unlessBuilt $ do
      targetStamp <- safeStampTarget existingTarget
      if isNothing targetStamp then return False `debug'` "-not built"
      else if targetStamp > topLevelStamp then return False `debug'` "-modified"
      else return True `debug'` "+clean"
    Nothing -> do
      record <- getTargetRecord key
      case record of
        -- If there is no database for this target and it doesn't exist than it has never been built, or it is
        -- a source file that we have never seen before. Either way, return False.
        Nothing -> return False `debug'` "-new target"
        Just record'
          -- If the target was built in error last time, then it is not up to date.
          | recordErrored record' -> return False `debug'` "-errored"
          | otherwise -> do
              (existingTarget, targetStamp) <- stampBuiltTarget record'
              -- If neither a target or a phony target exists, then the target is obviously not up to date
              if isNothing targetStamp then return False `debug'` "-not built"
              else unlessBuilt $ do
                dirty <- isDirty tempKey
                -- If we have already checked off this target as dirty, don't delay, return not up to date
                -- Note: If the target is clean, that does not mean that it is not newer than the top level target
                -- so we still have to check the timestamps.
                if dirty then remember (Dirty tempKey) >> return False `debug'` "-dirty"
                -- If the target stamp is greater (newer) than the top level stamp then the target
                -- has been modified relative to the top level target.
                -- NOTE: We do not mark this target as dirty. Just because it is newer than this top
                -- level target, does not mean that it is newer than every future top level target
                -- in subsequent instances of redo.
                else if targetStamp > topLevelStamp then return False `debug'` "-modified"
                else do
                  clean <- isClean tempKey
                  -- If we have already checked off this target as clean, there is no need to check again
                  if clean then remember (Clean tempKey existingTarget) >> return True `debug'` "+clean"
                  else do
                    -- Perform additional checks that can be done after checking the timestamp.
                    -- These checks no longer depend on the top level target, they only depend
                    -- on the current target. So if they check out, then we don't need to run
                    -- them again, thus based on the return from upToDate''' we cache whether
                    -- the target is marked "dirty" or "clean"
                    ret <- upToDate''' level doDebug targetStamp target key record'
                    if ret then markClean tempKey >> remember (Clean tempKey existingTarget) >> return True
                    else markDirty tempKey >> remember (Dirty tempKey) >> return False
  where
    -- Convenient debug function:
    debug' status string = if doDebug then debugUpToDate level target status string else status
    -- Remember the verdict for this target for the rest of this process:
    remember :: Verdict -> IO ()
    remember verdict' = modifyIORef' verdicts $ Map.insert stored verdict'
    -- If we have built this target already this session, and the level of recursion is 0 we
    -- know we are trying to rebuild this target but it has already built so it is up to date.
    -- If the level of recursion is greater than zero we know that this target is a newly
    -- rebuilt dependency of the current target, so that target needs to be rebuilt too, so
    -- it is not up to date.
    unlessBuilt :: IO Bool -> IO Bool
    unlessBuilt notBuilt = do
      built <- isBuilt tempKey
      if built then if level == 0 then return True `debug'` "+already built"
                                  else return False `debug'` "-newly built"
      else notBuilt
    -- Stamp the target if it exists, otherwise its phony target if that exists:
    stampBuiltTarget :: TargetRecord -> IO (Target, Maybe Stamp)
    stampBuiltTarget record = do
      targetStamp <- safeStampTarget target
      case (targetStamp, recordPhony record) of
        (Nothing, Just phonyTarget) -> do phonyStamp <- safeStampTarget phonyTarget
                                          return (phonyTarget, phonyStamp)
        _ -> return (target, targetStamp)

-- A continuation of UpToDate''. This function checks if the target is a source
-- file or if a new do file was found or removed. Finally it checks to see if the
-- target's dependencies are up to date:
upToDate''' :: Int -> Bool -> Maybe Stamp -> Target -> Key -> TargetRecord -> IO Bool
upToDate''' level doDebug topLevelStamp target key record =
  if recordSource record then return True `debug'` "+source"
  else do
    doFile <- findDoFile target
    -- If no do file is found, but the database exists, than this file used to be buildable, but is
    -- now a newly marked source file.
    if isNothing doFile then return False `debug'` "-removed do"
    else do
      (builtDoFile, ifCreateDeps, ifChangeDeps) <- getTargetDependencies key record
      -- If the target exists but a new do file was found for it then we need to rebuilt it, so
      -- it is not up to date.
      if newDoFile doFile builtDoFile then return False `debug'` "-new do"
      else do
        -- Make sure all the deps for this target are up to date as well.
        upToDateDeps <- depsUpToDate (level+1) target record ifCreateDeps ifChangeDeps doDebug topLevelStamp
        if upToDateDeps then return True `debug'` "+deps up to date"
        else return False `debug'` "-dep(s) not up to date"
  where
    debug' status string = if doDebug then debugUpToDate level target status string else status
    -- Does the target have a new do file from the last time it was built?
    newDoFile :: Maybe DoFile -> Maybe DoFile -> Bool
    newDoFile doFile builtDoFile =
      -- We shouldn't expect a do file to build another do file by default, so skip this check
      -- otherwise we end up with uncorrect behavior
      takeExtension (unTarget target) /= ".do" && doFile /= builtDoFile

-- Are a target's redo-create or redo-always or redo-ifchange dependencies up to date?
-- If so return, true, otherwise return false. Note that this function recurses on a target's
-- dependencies to make sure the dependencies are up to date.
depsUpToDate :: Int -> Target -> TargetRecord -> [Target] -> [StoredTarget] -> Bool -> Maybe Stamp -> IO Bool
depsUpToDate level target record ifCreateDeps ifChangeDeps doDebug topLevelStamp =
  -- redo-always - if an always dependency exists, we need to return False immediately
  if recordAlways record then return False `debug'` "-dep always"
  else do
    -- redo-ifcreate - if one of those files was created, we need to return False immediately
    depCreated' <- mapOr doesTargetExist ifCreateDeps
    if depCreated' then return False `debug'` "-dep created"
    -- redo-ifchange - check these files hashes against those stored to determine if they are up to date
    --                 then recursively check their dependencies to see if they are up to date
    else mapAnd (upToDate' (level+1) doDebug topLevelStamp) ifChangeDeps
  where
    debug' status string = if doDebug then debugUpToDate level target status string else status

-- Helper for debugging:
debugUpToDate :: Int -> Target -> c -> String -> c
debugUpToDate depth file a string = debug a (createSpaces (depth*2) ++ string ++ createSpaces paddingToAppend ++ " -- " ++ unTarget file)
  where createSpaces num = concat $ replicate num " "
        stringWidth = 12
        paddingToAppend = stringWidth - length string

-- Function which basically does "and `liftM` mapM" but has the optimization of not continuing evaluation
-- if a "False" is found. This helps prevent infinite loops if dependencies are circular.
mapAnd :: (Monad m) => (a -> m Bool) -> [a] -> m Bool
mapAnd _ [] = return True
mapAnd func (x:xs) = do boolean <- func x
                        if boolean then mapAnd func xs
                        -- Optimization: cut the evaluation short if a single False is found
                        else return False
-- Function which basically does "or `liftM` mapM" but has the optimization of not continuing evaluation
-- if a "True" is found.
mapOr :: (Monad m) => (a -> m Bool) -> [a] -> m Bool
mapOr _ [] = return False
mapOr func (x:xs) = do boolean <- func x
                       -- Optimization: cut the evaluation short if a single True is found
                       if boolean then return True
                       else mapOr func xs
