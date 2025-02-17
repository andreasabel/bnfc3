{-# LANGUAGE NoImplicitPrelude #-}

module Main where

import BNFC.Prelude
import Data.ByteString.Lazy.UTF8 as BS (ByteString, fromString)
import Test.Tasty
import Test.Tasty.Golden

import BNFC.Main (CommandResult (CompileResult), bnfcArgs)
import Paths_BNFC3 (getDataDir)

main :: IO ()
main = do
  dir <- getDataDir
  defaultMain (texFile dir)

texFile :: FilePath -> TestTree
texFile dir = testGroup "Latex" $ map (checkTexFile dir) examples

checkTexFile :: FilePath -> (String, String) -> TestTree
checkTexFile dir (testName, testPath) =
  goldenVsString testName golden action
 where
  golden :: FilePath
  golden = dir </> "test/latex/tex" </> testName <.> "golden"
  action :: IO ByteString
  action = do
    let filename = dir </> "examples" </> testPath <.> "cf"
    CompileResult ((Just result, _), _) <- bnfcArgs ["latex", filename]
    let (Just file) = lookup (testName <.> "tex") result
    return $ BS.fromString file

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
