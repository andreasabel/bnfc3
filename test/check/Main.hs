{-# LANGUAGE NoImplicitPrelude #-}

module Main where

import BNFC.Prelude

import Test.Tasty
import Test.Tasty.Silver

import BNFC.Main   (bnfcArgs, runBnfcArgs, Msgs)
import Paths_BNFC3 (getDataDir)

import Data.Text (pack)

import System.FilePath ((</>), (<.>))

main :: IO ()
main = do
  dir <- getDataDir
  defaultMain (tests dir)

tests :: FilePath -> TestTree
tests dir = testGroup "Tests" [checksSucceed dir, checksFail dir]

checksSucceed :: FilePath -> TestTree
checksSucceed dir = testGroup "Succeed" $ map checkFile (succeedChecks dir)

checksFail :: FilePath -> TestTree
checksFail dir = testGroup "Fail" $ map checkFile (failChecks dir)

checkFile :: String
          -> TestTree
checkFile testName =
  goldenVsAction testName golden action (pack . unlines . drop 1)
  where
    golden :: FilePath
    golden = testName <.> "golden"
    action :: IO Msgs
    action = do
      let filename = testName <.> "cf"
      ((_, _), msgs) <- runBnfcArgs [ filename, "check"]
      return msgs

succeedChecks :: FilePath -> [String]
succeedChecks dir = map (dir </>) $
    map ("test/check/succeed/" ++)
    ( [ "CMM"
      , "EmptyToken"
      , "EmptyCommentDelimiter"
      , "IntegerList"
      , "DuplicateRHS"
      , "NonUniformList"
      ]
      ++
      map ("define/" </>)
        [ "ParameterShouldBeLowerCase"
        , "ShadowingParameter"
        , "ShadowedByParameter"
        ]
    )
    ++
    map ("examples/" </>)
      [ "Alfa/Alfa"
      , "C/C"
      , "C/C4"
      , "Calc/Calc"
      -- , "define/DefinedRules"
      , "GF/gf"
      , "Java/java"
      , "Javalette/JavaletteLight"
      , "LBNF/LBNF"
      , "OCL/OCL"
      , "cpp/cpp"
      , "cubicaltt/cubicaltt"
      , "fstStudio/fstStudio"
      , "haskell-core/Core"
      , "prolog/Prolog"
      ]

failChecks :: FilePath -> [String]
failChecks dir = map ((dir </> "test/check/fail/") </>) $
  [ "delimiters"
  , "MixingListAndOrdinary"
  , "MixingTokenAndRules"
  , "BothSeparatorAndTerminator"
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
  map ("define/" ++)
    [ "DroppingSpuriousArguments"
    , "DroppingSpuriousParameters"
    , "ExpectedVsInferredType"
    , "IgnoringUndeclaredFunction"
    , "ListsDontInhabitType"
    , "MissingArguments"
    , "NotEnoughParameters"
    , "UndefinedLabel"
    ]
