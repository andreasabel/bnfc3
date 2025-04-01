{-# LANGUAGE NoImplicitPrelude #-}

module Main where

import BNFC.Prelude
import Data.ByteString.Lazy.UTF8 as BS (ByteString, fromString)
import Data.List (stripPrefix)
import Test.Tasty
import Test.Tasty.Golden

import BNFC.Main (CommandResult (CheckCmdResult), bnfcArgsSilent)
import Paths_BNFC3 (getDataDir)

main :: IO ()
main = do
  root <- getDataDir
  defaultMain $ tests root "test/check"

tests :: FilePath -> FilePath -> TestTree
tests root dir = testGroup "Tests" [checksSucceed root dir, checksFail root dir]

checksSucceed :: FilePath -> FilePath -> TestTree
checksSucceed root dir = testGroup "Succeed" $ map (checkFile root dir) succeedChecks

checksFail :: FilePath -> FilePath -> TestTree
checksFail root dir = testGroup "Fail" $ map (checkFile root dir) failChecks

checkFile
  :: FilePath
  -- ^ Data (= root) directory.
  -> FilePath
  -- ^ Testsuite (= base) directory.
  -> FilePath
  -- ^ Path to test file, also serving as test name.
  -> TestTree
checkFile root dir name =
  goldenVsString name golden action
 where
  file :: FilePath
  file = root </> dir </> name
  golden :: FilePath
  golden = file <.> "golden"
  action :: IO ByteString
  action = do
    let filename = file <.> "cf"
    (CheckCmdResult _success, msgs) <- bnfcArgsSilent ["check", filename]
    return $ BS.fromString $ unlines $ map (strip root . unpack) $ drop 1 msgs
  strip :: String -> String -> String
  strip pref full = fromMaybe full $ stripPrefix pref full

succeedChecks :: [String]
succeedChecks =
  map
    ("succeed" </>)
    ( [ "CMM"
      , "EmptyToken"
      , "EmptyCommentDelimiter"
      , "IntegerList"
      , "DuplicateRHS"
      , "NonUniformList"
      ]
        ++ map
          ("define" </>)
          [ "ParameterShouldBeLowerCase"
          , "ShadowingParameter"
          , "ShadowedByParameter"
          ]
    )
    ++ map
      ("examples" </>)
      [ "Alfa"
      , "C"
      , "C4"
      , "Calc"
      , "DefinedRules"
      , "GF"
      , "Java"
      , "JavaletteLight"
      , "LBNF"
      , "OCL"
      , "Cpp"
      , "Cubicaltt"
      , "FstStudio"
      , "Core"
      , "Prolog"
      ]

failChecks :: [String]
failChecks =
  map ("fail" </>)
    $ [ "delimiters"
      , "MixingListAndOrdinary"
      , "MixingTokenAndRules"
      , "BothConsAndSnoc"
      , "BothSeparatorAndTerminator"
      , "EmptyGrammar"
      , "EmptyToken"
      , "NullableToken"
      , "IllformedBlockComment"
      , "ConflictingLayoutKeyword"
      , "UndefinedEntryPoint"
      , -- , "CoercionsOfBuiltinCat"
        "CoercionsOfCoerceCat"
      , "CoercionsOfTokenCat"
      , "UnknownCatName"
      , "CoerceBuiltinCat"
      , "CoerceTokenCat"
      , "DuplicateLabel"
      , "DuplicateRHS"
      , "InvalidListRule"
      , "InvalidListDef"
      , "InvalidListLabelNil"
      , "InvalidListLabelCons"
      , "InvalidListLabelSnoc"
      , "InvalidListLabelSg"
      , "InvalidLabelNil"
      , "InvalidLabelCons"
      , "InvalidLabelSnoc"
      , "InvalidLabelSg"
      , "InvalidLabelWild"
      , "NonTerminatingList"
      ]
    ++ map
      ("define" </>)
      [ "DroppingSpuriousArguments"
      , "DroppingSpuriousParameters"
      , "ExpectedVsInferredType"
      , "IgnoringUndeclaredFunction"
      , "ListsDontInhabitType"
      , "MissingArguments"
      , "NotEnoughParameters"
      , "UndefinedLabel"
      ]
