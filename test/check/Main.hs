{-# LANGUAGE NoImplicitPrelude #-}

module Main where

import BNFC.Prelude

import Test.Tasty
import Test.Tasty.Silver

import BNFC.Main   (runBnfcArgs, Msgs)
import Paths_BNFC3 (getDataDir)

import Data.List (stripPrefix)
import Data.Text (pack)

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
  :: FilePath  -- ^ Data (= root) directory.
  -> FilePath  -- ^ Testsuite (= base) directory.
  -> FilePath  -- ^ Path to test file, also serving as test name.
  -> TestTree
checkFile root dir name =
  goldenVsAction name golden action (pack . unlines . drop 1)
  where
    file :: FilePath
    file = root </> dir </> name
    golden :: FilePath
    golden = file <.> "golden"
    action :: IO Msgs
    action = do
      let filename = file <.> "cf"
      ((_, _), msgs) <- runBnfcArgs [ filename, "check"]
      return $ map (strip root) msgs
    strip :: String -> String -> String
    strip pref full = fromMaybe full $ stripPrefix pref full

succeedChecks :: [String]
succeedChecks =
    map ("succeed" </>)
    ( [ "CMM"
      , "EmptyToken"
      , "EmptyCommentDelimiter"
      , "IntegerList"
      , "DuplicateRHS"
      , "NonUniformList"
      ]
      ++
      map ("define" </>)
        [ "ParameterShouldBeLowerCase"
        , "ShadowingParameter"
        , "ShadowedByParameter"
        ]
    )
    ++
    map ("examples" </>)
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
failChecks = map ("fail" </>) $
  [ "delimiters"
  , "MixingListAndOrdinary"
  , "MixingTokenAndRules"
  , "BothSeparatorAndTerminator"
  , "EmptyGrammar"
  , "EmptyToken"
  , "NullableToken"
  , "IllformedBlockComment"
  , "ConflictingLayoutKeyword"
  , "UndefinedEntryPoint"
  -- , "CoercionsOfBuiltinCat"
  , "CoercionsOfCoerceCat"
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
  , "InvalidListLabelSg"
  , "InvalidLabelNil"
  , "InvalidLabelCons"
  , "InvalidLabelSg"
  , "InvalidLabelWild"
  ]
  ++
  map ("define" </>)
    [ "DroppingSpuriousArguments"
    , "DroppingSpuriousParameters"
    , "ExpectedVsInferredType"
    , "IgnoringUndeclaredFunction"
    , "ListsDontInhabitType"
    , "MissingArguments"
    , "NotEnoughParameters"
    , "UndefinedLabel"
    ]
