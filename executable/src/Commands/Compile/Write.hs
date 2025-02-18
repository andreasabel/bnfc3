{-# LANGUAGE OverloadedStrings #-}

-- | Backend write module.
--
-- Defines useful functions to write the backend output to files.
module Commands.Compile.Write (printFiles, writeFiles) where

import BNFC.Interface
import BNFC.Prelude
import Control.DeepSeq (rnf)
import Control.Monad.IO.Class
import Data.Text.IO qualified as T
import System.Directory (createDirectoryIfMissing)
import System.IO (hClose, openFile, pattern ReadMode)
import System.IO.Error

import Commands.Utils

printFiles :: FilePath -> FileOutputs -> CommandM ()
printFiles root = mapM_ (printFile root)

printFile :: FilePath -> FileContents -> CommandM ()
printFile root contents = printFileRep (root </> filePath contents) (fileContents contents)

-- | Print what files BNFC would write, without writing anything.
printFileRep :: FilePath -> Text -> CommandM ()
printFileRep path s =
  either newFile updateFile =<< liftIO (tryIOError (readFile' path))
 where
  tPath = pack path

  -- Case: file does not exist yet.
  newFile _ = do
    output $ "Would write new file " <> tPath

  -- Case: file exists with content @old@.
  updateFile old = do
    if s == old -- test is O(1) space, O(n) time
      then do
        output $ "Would refresh unchanged file " <> tPath
      else do
        let bak = tPath <> ".bak"
        output $ "Would write file " <> tPath <> " (saving old file as " <> bak <> ")"

writeFiles :: FilePath -> FileOutputs -> CommandM ()
writeFiles root =
  mapM_ (writeFile' root)

-- writes file and creates directory if missing
writeFile' :: FilePath -> FileContents -> CommandM ()
writeFile' root file = do
  liftIO $ createDirectoryIfMissing True (root </> dropFileName (filePath file))
  writeFileRep (root </> (filePath file)) (fileContents file)

-- | Write a file, after making a backup of an existing file with the same name.
-- If an old version of the file exist and the new version is the same,
-- keep the old file and don't create a .bak file.
-- / New version by TH, 2010-09-23
writeFileRep :: FilePath -> Text -> CommandM ()
writeFileRep path s =
  either newFile updateFile =<< liftIO (tryIOError (readFile' path))
 where
  tPath = pack path
  -- Case: file does not exist yet.
  newFile _ = do
    output $ "writing new file " <> tPath
    lift $ T.writeFile path s

  -- Case: file exists with content @old@.
  updateFile old = do
    -- Write new content.
    lift $ T.writeFile path s
    if s == old -- test is O(1) space, O(n) time
      then do
        output $ "refreshing unchanged file " <> tPath
      else do
        let bak = path <> ".bak"
            tBak = pack $ bak
        output $ "writing file " <> tPath <> " (saving old file as " <> tBak <> ")"
        lift $ T.writeFile bak old

-- Force reading of contents of files to achieve compatibility with
-- Windows IO handling, as combining lazy IO with `readFile` and
-- 2x `renameFile` on the open `path` file complains with:
--
-- "bnfc.exe: Makefile: MoveFileEx "Makefile" "Makefile.bak": permission
-- denied (The process cannot access the file because it is being used
-- by another process.)"
readFile' :: FilePath -> IO Text
readFile' path' = do
  inFile <- openFile path' ReadMode
  contents <- T.hGetContents inFile
  rnf contents `seq` hClose inFile
  return contents
