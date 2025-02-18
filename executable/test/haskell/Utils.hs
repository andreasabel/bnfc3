module Utils where

import BNFC.Interface (FileContents (..))
import BNFC.Prelude
import Data.ByteString.Lazy.UTF8 as BS (ByteString, fromString)
import Test.Tasty (TestTree)
import Test.Tasty.Golden

import BNFC.Main (CommandResult (CompileResult), CompileResult (..), bnfcArgsSilent)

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
  basePath :: FilePath
  basePath = dir </> "test/haskell" </> goldenDir
  golden :: FilePath
  golden = basePath </> testName <.> "golden"
  outDir :: FilePath
  outDir = basePath </> "out" </> testName
  action :: IO ByteString
  action = do
    let grammar = dir </> "examples" </> testPath <.> "cf"
    (CompileResult (CR {compileOutputs}), _) <-
      bnfcArgsSilent $ ["haskell", grammar, "-o", outDir] ++ opts
    -- If no file was generated (e.g. when no layout is used no Layout.hs is generated)
    -- we return the empty golden value.
    let oldStyle = \x -> (filePath x, BS.fromString . unpack $ fileContents x)
    return
      $ flip (maybe mempty) compileOutputs
      $ \files ->
        fromMaybe mempty $ lookup (checkName ++ testName <.> checkExt) (map oldStyle files)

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
