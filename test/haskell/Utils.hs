module Utils where

import BNFC.Prelude

import BNFC.Main   (runBnfcArgs)

import Test.Tasty
import Test.Tasty.Silver

import Data.Text (pack)

-- | Check file produced by action against golden file.
checkFile :: FilePath           -- ^ Data (= base) directory.
          -> FilePath           -- ^ Golden values directory (relative to test dir).
          -> String             -- ^ Name of the file to check.
          -> String             -- ^ Extension of the file to check.
          -> [String]           -- ^ Haskell options.
          -> (String, String)   -- ^ Example grammar name and path.
          -> TestTree
checkFile dir goldenDir checkName checkExt opts (testName, testPath) =
  goldenVsAction testName golden action pack
  where
    golden :: FilePath
    golden = dir </> "test/haskell" </> goldenDir </> testName <.> "golden"
    action :: IO String
    action = do
      let grammar = dir </> "examples" </> testPath <.> "cf"
      ((Just result, _), _) <- runBnfcArgs $ [ grammar, "haskell" ] ++ opts
      let (Just file) = lookup (checkName ++ testName <.> checkExt) result
      return file

-- Example files: name + path
examples :: [(String, String)]
examples =
  [ ("Alfa", "Alfa/Alfa")
  , ("C", "C/C")
  , ("C4", "C/C4")
  , ("Calc", "Calc/Calc")
  , ("GF", "GF/GF")
  , ("Java", "Java/Java")
  , ("JavaletteLight", "Javalette/JavaletteLight")
  , ("LBNF", "LBNF/LBNF")
  , ("OCL", "OCL/OCL")
  , ("Cpp", "Cpp/Cpp")
  , ("Cubicaltt", "Cubicaltt/Cubicaltt")
  , ("FstStudio", "FstStudio/FstStudio")
  , ("Core", "Haskell-core/Core")
  , ("Prolog", "Prolog/Prolog")
  ]
