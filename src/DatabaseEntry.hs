{-# LANGUAGE DerivingStrategies, ScopedTypeVariables #-}
module DatabaseEntry(Entry(..), doesEntryExist, removeEntry, createEntry, writeEntry, appendEntry, readEntry1, readEntry,
                     createDirectoryEntry, readRawEntry) where

import Control.Exception (catch, bracket, SomeException(..))
import qualified Data.ByteString.Char8 as BS
import System.Directory (listDirectory)
import System.FilePath ((</>), takeDirectory)
import System.Posix.Files (fileExist, stdFileMode)
import qualified System.Posix.Directory.ByteString as Raw
import System.Posix.IO (openFd, closeFd, OpenMode(..), OpenFileFlags(..), defaultFileFlags)

import FilePathUtil

---------------------------------------------------------------------
-- Type Definitions:
---------------------------------------------------------------------
-- This file stores name value pairs as directories. The entry is the
-- name and is stored as a directory. A list of values can be stored
-- inside of an entry, represented by nested directories.
newtype Entry = Entry { entryToFilePath :: FilePath } deriving stock (Eq, Show) -- The meta directory associated with a target

---------------------------------------------------------------------
-- Existance functions:
---------------------------------------------------------------------
doesEntryExist :: Entry -> IO Bool
doesEntryExist entry = fileExist $ entryToFilePath entry

---------------------------------------------------------------------
-- Functions writing meta files:
---------------------------------------------------------------------
-- An entry with no values, and each value of an entry, is an empty file. Only an entry
-- that holds values is a directory. Files are used wherever possible because they are much
-- cheaper to create than directories. Nothing here depends on which of the two a name is,
-- so values that were written as directories are still read correctly.
--
-- Create an empty file, without complaining if it already exists as a file or a directory.
-- If the directory it belongs in is missing, that is created too.
createFile :: FilePath -> IO ()
createFile file = catch create (\(_ :: SomeException) -> catch (safeCreateDirectoryRecursive (takeDirectory file) >> create)
                                                               (\(_ :: SomeException) -> return ()))
  where create = closeFd =<< openFd file WriteOnly defaultFileFlags { creat = Just stdFileMode }

-- Creation of an empty database entry:
createEntry :: Entry -> IO ()
createEntry entry = createFile (entryToFilePath entry)

-- Creation of an empty database entry which is a directory, so that it has its own timestamp
-- that does not change when it is read:
createDirectoryEntry :: Entry -> IO ()
createDirectoryEntry entry = do
  safeRemoveDirectoryRecursive entry'
  safeCreateDirectoryRecursive entry'
  where entry' = entryToFilePath entry

-- Removal of an database entry:
removeEntry :: Entry -> IO ()
removeEntry entry = safeRemoveDirectoryRecursive (entryToFilePath entry)

-- Write to a newly created entry or overwrite the previous entry:
writeEntry :: Entry -> String -> IO ()
writeEntry entry contents = do
  safeRemoveDirectoryRecursive entry'
  createFile (entry' </> contents)
  where entry' = entryToFilePath entry

-- Write a new value to the entry:
appendEntry :: Entry -> String -> IO ()
appendEntry entry contents = createFile (entryToFilePath entry </> contents)

-- Read the first value of the entry
readEntry1 :: Entry -> IO String
readEntry1 entry = do
  contents <- listDirectory entry'
  case contents of
    (x:_) -> return x
    [] -> error $ "readEntry1: empty directory " ++ entry'
  where entry' = entryToFilePath entry

-- Read all of the values from an entry
readEntry :: Entry -> IO [String]
readEntry entry = listDirectory entry'
  where entry' = entryToFilePath entry

-- Read all of the values from an entry as the operating system holds them, without
-- decoding them. This is much quicker when most of the values will only be compared.
readRawEntry :: Entry -> IO [BS.ByteString]
readRawEntry entry = do
  directory <- encodeFilePath $ entryToFilePath entry
  bracket (Raw.openDirStream directory) Raw.closeDirStream (readValues [])
  where readValues values stream = do
          value <- Raw.readDirStream stream
          if BS.null value then return values
          else readValues (if value == BS.pack "." || value == BS.pack ".." then values else value : values) stream
