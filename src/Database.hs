{-# LANGUAGE ScopedTypeVariables, DerivingStrategies #-}

module Database (clearRedoTempDirectory, initializeTargetDatabase, storePhonyTarget, markClean, storeIfCreateDep,
                 markDirty, storeStamp, doesDatabaseExist, storeIfChangeDeps, storeAlwaysDep, getBuiltTargetPath,
                 isDirty, initializeSourceDatabase, isClean, getDoFile, getStamp, getKey, getTempKey, getKeys,
                 TempKey(..), Key(..), initializeSession, getTargetLockFile, getJobServerPipe,
                 getStdoutFile, getTempFile, markBuilt, isBuilt, markErrored, redoReset,
                 TargetRecord(..), getTargetRecord, getTargetDependencies,
                 StoredTarget, storedTarget, unstoredTarget) where

import Control.Exception (catch, bracket, SomeException(..), IOException)
import Control.Monad (when, unless)
import qualified Data.ByteString.Char8 as BS
import Crypto.Hash (hashWith, MD5(..), Digest)
import qualified Data.ByteArray
import Data.Hex (hex)
import Data.Bool (bool)
import Data.Char (isDigit, ord)
import Data.List (foldl')
import Data.Ratio ((%))
import System.Directory (getAppUserDataDirectory, getTemporaryDirectory, doesDirectoryExist, listDirectory)
import System.FileLock (SharedExclusive(..), lockFile, unlockFile)
import System.FilePath ((</>), takeDirectory)
import System.Exit (exitFailure)
import System.Environment (getEnv, setEnv, lookupEnv)
import System.Posix.User (getEffectiveUserID)
import System.Random (randomRIO)
import System.Process (callProcess)
import System.IO (hFlush, stdout)
import System.IO.Unsafe (unsafePerformIO)

import DatabaseEntry
import PrettyPrint
import FilePathUtil
import Types

---------------------------------------------------------------------
-- Type Definitions:
---------------------------------------------------------------------
newtype Key = Key { keyToFilePath :: FilePath } deriving stock (Show, Eq) -- The database key for a target
newtype TempKey = TempKey { tempKeyToFilePath :: FilePath } deriving stock (Show, Eq) -- The database key for a target

---------------------------------------------------------------------
-- Root database directory getters:
---------------------------------------------------------------------
-- None of these directories change while redo runs, and they are needed for every
-- database access, so each one is worked out only once.
--
-- Directory for storing and fetching data on dependencies of redo targets.
redoMetaDirectory :: IO FilePath
redoMetaDirectory = return theMetaDirectory

{-# NOINLINE theMetaDirectory #-}
theMetaDirectory :: FilePath
theMetaDirectory = unsafePerformIO $ getAppUserDataDirectory "redo"

getUsername :: IO String
getUsername = do
  mUsername <- lookupEnv "USERNAME"
  case mUsername of
    Just u | not (null u) -> return u
    _ -> do
      mUser <- lookupEnv "USER"
      case mUser of
        Just u | not (null u) -> return u
        _ -> do
          -- Fallback to UID which acts like $USERNAME or $USER
          -- if neither exist.
          show <$> getEffectiveUserID

-- Directory for storing temporary data:
-- Note: this must not be used before the session has been initialized.
redoTempDirectory :: IO FilePath
redoTempDirectory = return theTempDirectory

{-# NOINLINE theTempDirectory #-}
theTempDirectory :: FilePath
theTempDirectory = unsafePerformIO $ do
  base <- getTemporaryDirectory
  session <- getEnv "REDO_SESSION"
  user <- getUsername
  return $ base </> "redo-" ++ user </> session

-- Directory for storing dependency database entries for redo targets and sources
redoDatabaseDirectory :: IO FilePath
redoDatabaseDirectory = return theDatabaseDirectory

{-# NOINLINE theDatabaseDirectory #-}
theDatabaseDirectory :: FilePath
theDatabaseDirectory = theMetaDirectory </> "database"

-- Directory for storing stamps of redo targets and sources. We need this to
-- persist failed builds, which is why it is not integrated into the database
-- directory. The database directory is reset at the beginning of a rebuild
-- for a target.
redoStampDirectory :: IO FilePath
redoStampDirectory = return theStampDirectory

{-# NOINLINE theStampDirectory #-}
theStampDirectory :: FilePath
theStampDirectory = theMetaDirectory </> "stamps"

-- Directory for storing single redo session cached information. This speeds up
-- the upToDate function
redoCacheDirectory :: IO FilePath
redoCacheDirectory = return theCacheDirectory

{-# NOINLINE theCacheDirectory #-}
theCacheDirectory :: FilePath
theCacheDirectory = theTempDirectory </> "cache"

-- The directory holding all lock files:
lockFileDirectory :: FilePath -> IO FilePath
lockFileDirectory name = do
  user <- getUsername
  base <- getTemporaryDirectory
  return $ base </> "redo-" ++ user ++ "-locks" </> name

-- Directory for storing target file locks to synchronize parallel builds of targets.
-- Uses a global directory so locks work across separate redo sessions.
redoTargetLockFileDirectory :: IO FilePath
redoTargetLockFileDirectory = return theTargetLockFileDirectory

{-# NOINLINE theTargetLockFileDirectory #-}
theTargetLockFileDirectory :: FilePath
theTargetLockFileDirectory = unsafePerformIO $ do
  dir <- lockFileDirectory "targets"
  safeCreateDirectoryRecursive dir
  return dir

-- Directory for storing database file locks to synchronize parallel database access.
-- Uses a global directory so locks work across separate redo sessions.
redoDatabaseLockFileDirectory :: IO FilePath
redoDatabaseLockFileDirectory = return theDatabaseLockFileDirectory

{-# NOINLINE theDatabaseLockFileDirectory #-}
theDatabaseLockFileDirectory :: FilePath
theDatabaseLockFileDirectory = unsafePerformIO $ do
  dir <- lockFileDirectory "db"
  safeCreateDirectoryRecursive dir
  return dir

-- Directory for storing temporary target files to automically building redo files
redoTempTargetDirectory :: IO FilePath
redoTempTargetDirectory = return $ theTempDirectory </> "temp"

-- Directory for storing temporary target files to automically building redo files
redoStdoutTargetDirectory :: IO FilePath
redoStdoutTargetDirectory = return $ theTempDirectory </> "stdout"

---------------------------------------------------------------------
-- Functions for getting database directories for a target:
---------------------------------------------------------------------
-- Get the lock file prefix for a target:
getTargetLockFileBase :: TempKey -> IO FilePath
getTargetLockFileBase key = do
  lockFileDir <- redoTargetLockFileDirectory
  return $ lockFileDir </> tempKeyToFilePath key

getDatabaseLockFileBase :: TempKey -> IO FilePath
getDatabaseLockFileBase key = do
  lockFileDir <- redoDatabaseLockFileDirectory
  return $ lockFileDir </> tempKeyToFilePath key

-- Get the temp file prefix for a target:
getTempTargetDatabase :: TempKey -> IO FilePath
getTempTargetDatabase key = do
  tempFileDir <- redoTempTargetDirectory
  return $ tempFileDir </> tempKeyToFilePath key

-- Get the stdout file prefix for a target:
getStdoutTargetDatabase :: TempKey -> IO FilePath
getStdoutTargetDatabase key = do
  stdoutFileDir <- redoStdoutTargetDirectory
  return $ stdoutFileDir </> tempKeyToFilePath key

-- Get the database directory for a target's stamp:
getStampDatabase :: Key -> IO FilePath
getStampDatabase key = do
  stampDir <- redoStampDirectory
  return $ stampDir </> keyToFilePath key

-- Get the database directory for a target:
getDatabase :: Key -> IO FilePath
getDatabase key = do
  databaseDirectory <- redoDatabaseDirectory
  return $ databaseDirectory </> keyToFilePath key

---------------------------------------------------------------------
-- Functions getting database entries:
---------------------------------------------------------------------
-- Generic function for getting a database entry with a certain name:
getDatabaseEntry :: FilePath -> Key -> IO Entry
getDatabaseEntry name key = do
  dbDir <- getDatabase key
  return $ Entry $ dbDir </> name

-- Get the database entry for a target's ifchange dependencies:
getSourceEntry :: Key -> IO Entry
getSourceEntry = getDatabaseEntry "y"

-- Get the database entry for a target's ifchange dependencies:
getIfChangeEntry :: Key -> IO Entry
getIfChangeEntry = getDatabaseEntry "r"

-- Get the database entry for a target's ifcreate dependencies:
getIfCreateEntry :: Key -> IO Entry
getIfCreateEntry = getDatabaseEntry "c"

-- Get the database entry for a target's ifcreate dependencies:
getErroredEntry :: Key -> IO Entry
getErroredEntry = getDatabaseEntry "e"

-- Get the database entry for a target's always dependencies:
getAlwaysEntry :: Key -> IO Entry
getAlwaysEntry = getDatabaseEntry "a"

-- Get the database entry for a target's always dependencies:
getPhonyTargetEntry :: Key -> IO Entry
getPhonyTargetEntry = getDatabaseEntry "p"

-- Get the database entry for a target's do file name:
getDoFileEntry :: Key -> IO Entry
getDoFileEntry = getDatabaseEntry "d"

-- Get the database entry for a target's stamp
getStampEntry :: Key -> IO Entry
getStampEntry key = do
  stampDir <- getStampDatabase key
  return $ Entry $ stampDir </> "s"

-- Get the cache directory for a target:
getCacheDatabase :: TempKey -> IO FilePath
getCacheDatabase key = do
  cacheDir <- redoCacheDirectory
  return $ cacheDir </> tempKeyToFilePath key

-- Generic function for getting a cache entry with a certain name:
getCacheEntry :: FilePath -> TempKey -> IO Entry
getCacheEntry name key = do
  cacheDir <- getCacheDatabase key
  return $ Entry $ cacheDir ++ name

-- Get the entry for marking a target clean:
getBuiltEntry :: TempKey -> IO Entry
getBuiltEntry = getCacheEntry "b"

-- Get the entry for marking a target clean:
getCleanEntry :: TempKey -> IO Entry
getCleanEntry = getCacheEntry "c"

-- Get the entry for marking a target dirty:
getDirtyEntry :: TempKey -> IO Entry
getDirtyEntry = getCacheEntry "d"

-- Get the filename for a lockfile for a particular target:
getTargetLockFile :: Target -> IO FilePath
getTargetLockFile target = do
  lockFileDir <- getTargetLockFileBase key
  return $ lockFileDir ++ "l"
  where key = getTempKey target

-- Get the filename for a lockfile for a particular database entry:
getDatabaseLockFile :: Key -> IO FilePath
getDatabaseLockFile key = do
  lockFileDir <- getDatabaseLockFileBase tempKey
  return $ lockFileDir ++ "l"
  where tempKey = keyToTempKey key

-- Get temporary target file for a particular target:
getTempFile :: Target -> IO FilePath
getTempFile target = do
  tempFileDir <- getTempTargetDatabase key
  return $ tempFileDir ++ "f"
  where key = getTempKey target

-- Get temporary target file for a particular target:
getStdoutFile :: Target -> IO FilePath
getStdoutFile target = do
  stdoutFileDir <- getStdoutTargetDatabase key
  return $ stdoutFileDir ++ "f"
  where key = getTempKey target

-- Get the file for the job server named pipe:
getJobServerPipe :: IO FilePath
getJobServerPipe = do
  lockFileDir <- redoTempDirectory
  return $ lockFileDir </> "tokenpipe"

---------------------------------------------------------------------
-- Private (non thread safe) functions creating and removing target databases:
---------------------------------------------------------------------
-- Create the database directory for a target:
createDatabase :: Key -> IO ()
createDatabase key = safeCreateDirectoryRecursive =<< getDatabase key

-- Remove a database directory:
removeDatabase :: Key -> IO ()
removeDatabase key = safeRemoveDirectoryRecursive =<< getDatabase key

-- Remove and then create a database directory:
refreshDatabase :: Key -> IO ()
refreshDatabase key = do
  removeDatabase key
  createDatabase key

---------------------------------------------------------------------
-- Private (non thread safe) functions modifying target databases:
---------------------------------------------------------------------
-- Store ifchange dependencies for a target:
storeIfChangeDep' :: Key -> Target -> IO ()
storeIfChangeDep' key dep = do
  ifChangeEntry <- getIfChangeEntry key
  appendEntry ifChangeEntry (escapeFilePath $ unTarget dep)

-- Cache the do file name in the target's database:
storeDoFile' :: Key -> DoFile -> IO ()
storeDoFile' key doFile = do
  doFileDir <- getDoFileEntry key
  writeEntry doFileDir (escapeFilePath $ unDoFile doFile)

-- Store a stamp for the target in the database:
storeStamp' :: Key -> Stamp -> IO ()
storeStamp' key stamp = do
  stampDir <- getStampEntry key
  writeEntry stampDir (show ratio)
  where ratio = toRational $ unStamp stamp

-- Mark a target as a source file in the cache:
markSource' :: Key -> IO ()
markSource' key = createEntry =<< getSourceEntry key

---------------------------------------------------------------------
-- Private functions for providing safe concurrent database access:
---------------------------------------------------------------------
withDatabaseLock :: Key -> IO a -> IO a
withDatabaseLock key action = do
  dbLockFile <- getDatabaseLockFile key
  bracket (lock dbLockFile) unlockFile (const action)
  where
    -- The directory for lock files is only created once, so if it has been removed
    -- since then, put it back and try again.
    lock file = catch (lockFile file Exclusive) (\(_ :: IOException) -> do
      safeCreateDirectoryRecursive $ takeDirectory file
      lockFile file Exclusive)

---------------------------------------------------------------------
-- Public functions getting keys for targets:
---------------------------------------------------------------------
-- Create a hash string for a target:
-- Note: For best results make sure you pass a canonicalized target
hashString :: Target -> FilePath
hashString target = hex $ BS.unpack $ Data.ByteArray.convert (hashWith MD5 (BS.pack $ unTarget target) :: Digest MD5)

-- Specialized pathify function for making key paths
keyPathify :: FilePath -> FilePath
keyPathify = pathify 3

-- Get the database for a given target:
getKey :: Target -> Key
getKey target = Key $ keyPathify $ hashString target

-- The cache key is simpler, since it is temporary we don't
-- need to make so many directories
getTempKey :: Target -> TempKey
getTempKey target = TempKey $ hashString target

-- Get both keys for a target, hashing it only once:
getKeys :: Target -> (Key, TempKey)
getKeys target = (Key $ keyPathify hash, TempKey hash)
  where hash = hashString target

-- Conversion function from key to tempKey (unused, but left commented jic)
-- tempKeyToKey :: TempKey -> Key
-- tempKeyToKey tempKey = Key $ keyPathify $ tempKeyToFilePath tempKey

-- Conversion function from tempKey to key
keyToTempKey :: Key -> TempKey
keyToTempKey key = TempKey $ unpathify $ keyToFilePath key

---------------------------------------------------------------------
-- Public functions initializing a redo session:
---------------------------------------------------------------------
initializeSession :: IO ()
initializeSession = do
  sessionNumber <- randomRIO (0, 1000000::Int)
  setEnv "REDO_SESSION" (show sessionNumber)
  createRedoTempDirectory

---------------------------------------------------------------------
-- Public functions creating and clearing the cache
---------------------------------------------------------------------
-- Clear entire temporary directory:
clearRedoTempDirectory :: IO ()
clearRedoTempDirectory = safeRemoveDirectoryRecursive =<< redoTempDirectory

-- Get the cache directory for a target:
createRedoTempDirectory :: IO ()
createRedoTempDirectory = do
  safeCreateDirectoryRecursive =<< redoCacheDirectory
  safeCreateDirectoryRecursive =<< redoTempTargetDirectory
  safeCreateDirectoryRecursive =<< redoStdoutTargetDirectory

---------------------------------------------------------------------
-- Public functions that need database locking:
---------------------------------------------------------------------
-- Create meta data folder for storing hashes and/or timestamps and return the folder name
-- We store a dependency for the target on the do file
-- Note: this function also blows out the old directory, which is good news because we don't want old
-- dependencies hanging around if we are rebuilding a file.
initializeTargetDatabase :: Key -> DoFile -> IO ()
initializeTargetDatabase key doFile = withDatabaseLock key func
  where func = do refreshDatabase key
                  -- Write out .do script as dependency:
                  storeIfChangeDep' key (Target $ unDoFile doFile)
                  -- Cache the do file:
                  storeDoFile' key doFile

initializeSourceDatabase :: Key -> Target -> IO ()
initializeSourceDatabase key target = withDatabaseLock key func
  where func = do stamp <- stampTarget target
                  -- A source file is initialized every time something depends on it, and most
                  -- of the time nothing about it has changed. Leave the database alone then.
                  current <- isCurrentSource stamp
                  unless current $ do
                    refreshDatabase key
                    -- Write out the source file stamp:
                    storeStamp' key stamp
                    -- Mark this target as source:
                    markSource' key
        -- Does the database already hold this target as a source, and nothing else, with this stamp?
        isCurrentSource stamp = do
          dbDir <- getDatabase key
          entries <- catch (listDirectory dbDir) (\(_ :: IOException) -> return [])
          if entries /= ["y"] then return False
          else (== Just stamp) <$> getStamp' key

-- Get the database directory for a target:
doesDatabaseExist :: Key -> IO Bool
doesDatabaseExist key = withDatabaseLock key func
  where func = doesDirectoryExist =<< getDatabase key

---------------------------------------------------------------------
-- Functions reading database values:
---------------------------------------------------------------------
-- Get the cached timestamp for when a target was last built. Return '.'
getStamp :: Key -> IO (Maybe Stamp)
getStamp key = withDatabaseLock key (getStamp' key)

-- Get the stamp, for when the database lock is already held:
getStamp' :: Key -> IO (Maybe Stamp)
getStamp' key = catch ( do
                  stampDir <- getStampEntry key
                  contents <- readEntry1 stampDir
                  return $ Just $ Stamp $ fromRational $ readRatio contents)
                (\(_ :: SomeException) -> return Nothing)

-- Read a rational number as written by show. Stamps are almost always of the form
-- "digits % digits", which is read directly because the general read is slow.
readRatio :: String -> Rational
readRatio string = case break (== ' ') string of
  (numerator, ' ':'%':' ':denominator) | isNumber numerator && isNumber denominator && toInteger' denominator /= 0
    -> toInteger' numerator % toInteger' denominator
  _ -> read string
  where isNumber digits = not (null digits) && all isDigit digits
        toInteger' :: String -> Integer
        toInteger' = foldl' (\total digit -> total * 10 + fromIntegral (ord digit - ord '0')) 0

-- What the database holds about a target, apart from its dependencies:
data TargetRecord = TargetRecord {
  recordErrored :: Bool,           -- the last build of the target failed
  recordSource :: Bool,            -- the target is a source file
  recordAlways :: Bool,            -- the target has an "always dirty" dependency
  recordPhony :: Maybe Target,     -- the stand in for a target that produces no file
  recordIfCreate :: Bool           -- the target has ifcreate dependencies
}

-- Get the record for a target, or Nothing if there is no database for it. This reads
-- everything with a single look at the database.
getTargetRecord :: Key -> IO (Maybe TargetRecord)
getTargetRecord key = withDatabaseLock key func
  where func = do dbDir <- getDatabase key
                  catch (Just . record dbDir <$> listDirectory dbDir) (\(_ :: IOException) -> return Nothing)
        record dbDir entries = TargetRecord {
          recordErrored = "e" `elem` entries,
          recordSource = "y" `elem` entries,
          recordAlways = "a" `elem` entries,
          recordPhony = if "p" `elem` entries then Just (Target $ dbDir </> "p") else Nothing,
          recordIfCreate = "c" `elem` entries }

-- A target named the way a dependency on it is stored in the database. Dependencies are
-- read in this form, and turning one back into a target takes some work, so they are
-- left this way until the target itself is needed.
newtype StoredTarget = StoredTarget BS.ByteString deriving stock (Eq, Ord)

storedTarget :: Target -> IO StoredTarget
storedTarget target = StoredTarget <$> encodeFilePath (escapeFilePath $ unTarget target)

unstoredTarget :: StoredTarget -> IO Target
unstoredTarget (StoredTarget name) = Target . unescapeFilePath <$> decodeFilePath name

-- Get the do file a target was last built with, its ifcreate dependencies, and its
-- ifchange dependencies, all at once:
getTargetDependencies :: Key -> TargetRecord -> IO (Maybe DoFile, [Target], [StoredTarget])
getTargetDependencies key record = withDatabaseLock key func
  where func = do doFile <- (listToDoFile <$> (readEntry =<< getDoFileEntry key)) `orElse` Nothing
                  ifCreateDeps <- if recordIfCreate record then readTargets =<< getIfCreateEntry key else return []
                  ifChangeDeps <- (map StoredTarget <$> (readRawEntry =<< getIfChangeEntry key)) `orElse` []
                  return (doFile, ifCreateDeps, ifChangeDeps)
        listToDoFile [] = Nothing
        listToDoFile (doFile:_) = Just $ DoFile $ unescapeFilePath doFile
        readTargets entry = (map (Target . unescapeFilePath) <$> readEntry entry) `orElse` []
        orElse action fallback = catch action (\(_ :: SomeException) -> return fallback)

-- The marks in the cache are each an empty entry that is only ever created, so
-- reading or writing one needs no lock.
--
-- Has the target been marked built in the cache?:
isBuilt :: TempKey -> IO Bool
isBuilt key = doesEntryExist =<< getBuiltEntry key

-- Has the target been marked clean in the cache?:
isClean :: TempKey -> IO Bool
isClean key = doesEntryExist =<< getCleanEntry key

-- Has the target been marked dirty in the cache?:
isDirty :: TempKey -> IO Bool
isDirty key = doesEntryExist =<< getDirtyEntry key

-- Retrieve the cached do file path stored in the database:
getDoFile :: Key -> IO (Maybe DoFile)
getDoFile key = withDatabaseLock key func
  where func = do doFileDir <- getDoFileEntry key
                  catch(readDoFile doFileDir) (\(_ :: SomeException) -> return Nothing)
                  where readDoFile dir = do doFile <- readEntry1 dir
                                            return $ Just $ DoFile $ unescapeFilePath doFile

-- Returns the path to the target, if it exists, otherwise it returns the path to the
-- phony target if it exists, else return Nothing
getBuiltTargetPath :: Key -> Target -> IO(Maybe Target)
getBuiltTargetPath key target = withDatabaseLock key func
  where func = do phonyEntry <- getPhonyTargetEntry key
                  returnTargetIfExists (returnPhonyIfExists (return Nothing) phonyEntry) target
                  where returnTargetIfExists failFunc file = bool failFunc (return $ Just file) =<< doesTargetExist file
                        returnPhonyIfExists failFunc entry = bool failFunc (return $ Just $ Target $ entryToFilePath entry) =<< doesEntryExist entry

---------------------------------------------------------------------
-- Functions writing database entries:
---------------------------------------------------------------------
-- Store many ifchange dependencies for a target at once:
storeIfChangeDeps :: Key -> [Target] -> IO ()
storeIfChangeDeps key deps = withDatabaseLock key (mapM_ (storeIfChangeDep' key) deps)

-- Store the ifcreate dep only if the target doesn't exist right now
storeIfCreateDep :: Key -> Target -> IO ()
storeIfCreateDep key dep = withDatabaseLock key (bool storeIfCreateDep'
  (putErrorStrLn ("Error: Running redo-ifcreate on '" ++ unTarget dep ++ "' failed because it already exists.") >> exitFailure) =<< doesTargetExist dep)
  where storeIfCreateDep' :: IO ()
        storeIfCreateDep' = do
          ifCreateEntry <- getIfCreateEntry key
          appendEntry ifCreateEntry (escapeFilePath $ unTarget dep)

-- Store an "always dirty" dependency for a target:
storeAlwaysDep :: Key -> IO ()
storeAlwaysDep key = withDatabaseLock key func
  where func = createEntry =<< getAlwaysEntry key

-- Store a phony target for the given target in the database:
storePhonyTarget :: Key -> IO ()
storePhonyTarget key = withDatabaseLock key func
  where func = do phonyTargetDir <- getPhonyTargetEntry key
                  createDirectoryEntry phonyTargetDir

-- Mark a target as errored in the database:
markErrored :: Key -> IO ()
markErrored key = withDatabaseLock key func
  where func = createEntry =<< getErroredEntry key

-- Mark a target as built in the cache:
markBuilt :: TempKey -> IO ()
markBuilt key = createEntry =<< getBuiltEntry key

-- Mark a target as clean in the cache:
markClean :: TempKey -> IO ()
markClean key = createEntry =<< getCleanEntry key

-- Mark a target as dirty in the cache:
markDirty :: TempKey -> IO ()
markDirty key = createEntry =<< getDirtyEntry key

-- Store a stamp for the target in the database:
storeStamp :: Key -> Stamp -> IO ()
storeStamp key stamp = withDatabaseLock key (storeStamp' key stamp)

-- redoReset - remove all redo state
redoReset :: IO ()
redoReset = do
  putStr "Resetting redo state... " >> hFlush stdout

  -- Gather paths to remove
  metaDir <- redoMetaDirectory
  user <- getUsername
  base <- getTemporaryDirectory
  let lockDir = base </> "redo-" ++ user ++ "-locks"
  let tempBaseDir = base </> "redo-" ++ user

  -- Check existence
  exists1 <- doesDirectoryExist metaDir
  exists2 <- doesDirectoryExist lockDir
  exists3 <- doesDirectoryExist tempBaseDir

  if exists1 || exists2 || exists3
    then do -- Fast bulk removal via rm -rf (faster than Haskell's
            -- removeDirectoryRecursive which does per-file stat+unlink)
            let dirs = [metaDir | exists1] ++ [lockDir | exists2] ++ [tempBaseDir | exists3]
            catch (callProcess "rm" ("-rf" : dirs))
                  (\(_ :: SomeException) ->
                    -- Fallback to Haskell removal if rm not available
                    mapM_ safeRemoveDirectoryRecursive dirs)
            putStrLn "done."
            when exists1 $ putStrLn $ "  Removed " ++ metaDir ++ " (build state)"
            when exists2 $ putStrLn $ "  Removed " ++ lockDir ++ " (lock files)"
            when exists3 $ putStrLn $ "  Removed " ++ tempBaseDir ++ " (temp/cache)"
            putStrLn "Redo state reset. Next build will start fresh."
    else putStrLn "nothing to reset. Redo state is already clean."
