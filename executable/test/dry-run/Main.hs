module Main where

import BNFC.Prelude
import System.Directory (doesFileExist)
import Test.Tasty
import Test.Tasty.HUnit

import BNFC.Main (runBnfcCompileArgs)
import Paths_BNFC3 (getDataDir)

main :: IO ()
main = do
  dir <- getDataDir
  defaultMain $ testDryRun dir

-- Test assessing that dry-run option writes no files.
testDryRun :: FilePath -> TestTree
testDryRun dir = testCase "No files written with dry-run option" (assertFilesNotExist dir "LBNF")

assertFilesNotExist
  :: FilePath
  -- ^ Data (= base) directory.
  -> FilePath
  -- ^ Directory for generated files.
  -> Assertion
assertFilesNotExist baseDir dir = do
  let filename = baseDir </> "examples/LBNF/LBNF" <.> "cf"
  _ <- runBnfcCompileArgs ["haskell", filename, "--dry-run", "-d"]
  mapM_ (uncurry $ assertFileNotExists baseDir dir) files

files :: [(FilePath, FilePath)]
files =
  [ ("Abs", "hs")
  , ("Print", "hs")
  , ("Test", "hs")
  , ("Skel", "hs")
  , ("Lex", "x")
  , ("Par", "y")
  ]

-- Asserts that a file does not exist.
assertFileNotExists
  :: FilePath
  -- ^ Data (= base) directory.
  -> FilePath
  -- ^ Directory for generated files.
  -> String
  -- ^ File name.
  -> String
  -- ^ File extension.
  -> Assertion
assertFileNotExists baseDir dir name ext = do
  let path = baseDir </> dir </> name <.> ext
      msg = "File " ++ (baseDir </> dir </> name <.> ext) ++ " already exists"
  fileExists <- doesFileExist path
  assertBool msg (not fileExists)
