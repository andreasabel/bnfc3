module Utils where

import BNFC.Interface (FileContents (..))
import BNFC.Prelude
import Data.ByteString.Lazy.UTF8 as BS (ByteString, fromString)
import Test.Tasty
import Test.Tasty.Golden

import BNFC.Main (CommandResult (CompileResult), CompileResult (..), bnfcArgs)

-- | Check file produced by action against golden file.
checkFile
  :: FilePath
  -- ^ Data (= base) directory.
  -> FilePath
  -- ^ Golden values directory (relative to test dir).
  -> String
  -- ^ Name of the file to check.
  -> String
  -- ^ Extension of the file to check.
  -> [String]
  -- ^ Haskell options.
  -> (String, String)
  -- ^ Example grammar name and path.
  -> TestTree
checkFile dir goldenDir checkName checkExt opts (testName, testPath) =
  goldenVsString testName golden action
 where
  golden :: FilePath
  golden = dir </> "test/haskell" </> goldenDir </> testName <.> "golden"
  action :: IO ByteString
  action = do
    let grammar = dir </> "examples" </> testPath <.> "cf"
    (CompileResult (CR {compileOutputs}), _) <- bnfcArgs $ ["haskell", grammar] ++ opts
    -- If no file was generated (e.g. when no layout is used no Layout.hs is generated)
    -- we return the empty golden value.
    let oldStyle = \x -> (filePath x, unpack $ fileContents x)
    return
      $ flip (maybe mempty) compileOutputs
      $ \files ->
        maybe mempty BS.fromString $ lookup (checkName ++ testName <.> checkExt) (map oldStyle files)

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
