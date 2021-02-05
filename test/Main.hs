{-# LANGUAGE NoImplicitPrelude #-}

module Main where

import BNFC.Prelude
import System.Exit (exitFailure)

import BNFC.Main   (bnfcArgs, runBnfcArgs)
import Paths_BNFC3 (getDataFileName)

main :: IO ()
main = do
  putStr $ unlines [ "", "Expect SUCCESS", "" ]
  testOwnGrammar
  checkerSucceed
  putStr $ unlines [ "", "Expect FAILURE", "" ]
  checkerFail

-- TODO use test framework like tasty

checkerSucceed :: IO ()
checkerSucceed =
  mapM_ (passFile <=< getDataFileName . ("test/check/succeed/" ++) . (++ ".cf")) $ concat
    [ [ "CMM"
      , "EmptyToken"
      , "EmptyCommentDelimiter"
      , "IntegerList"
      , "DuplicateRHS"
      ]
    , map ("define/" ++)
      [ "ParameterShouldBeLowerCase"
      , "ShadowingParameter"
      , "ShadowedByParameter"
      ]
    ]

testOwnGrammar :: IO ()
testOwnGrammar = passFile =<< getDataFileName "src/BNFC.cf"

checkerFail :: IO ()
checkerFail = do
  mapM_ (failFile <=< getDataFileName . ("test/check/fail/" ++) . (++ ".cf")) $ concat
    [ [ "delimiters"
      , "MixingListAndOrdinary"
      , "MixingTokenAndRules"
      , "BothSeparatorAndTerminator"
      , "NullableToken"
      , "IllformedBlockComment"
      , "ConflictingLayoutKeyword"
      , "UndefinedEntryPoint"
      , "CoercionsOfBuiltinCat"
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
   , map ("define/" ++)
     [ "DroppingSpuriousArguments"
     , "DroppingSpuriousParameters"
     , "ExpectedVsInferredType"
     , "IgnoringUndeclaredFunction"
     , "ListsDontInhabitType"
     , "MissingArguments"
     , "NotEnoughParameters"
     , "UndefinedLabel"
     ]
   ]

passFile :: FilePath -> IO ()
passFile = testFile True

failFile :: FilePath -> IO ()
failFile = testFile False

testFile :: Bool -> FilePath -> IO ()
testFile expected filename = do
  (result, msgs) <- runBnfcArgs [ filename]
  mapM_ putStrLn msgs
  unless (result == expected) exitFailure
