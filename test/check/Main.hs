{-# LANGUAGE NoImplicitPrelude #-}

module Main where

import BNFC.Prelude
import System.Exit (exitFailure)

import BNFC.Main   (bnfcArgs, runBnfcArgs)
import Paths_BNFC3 (getDataFileName)

main :: IO ()
main = do
  --putStr $ unlines [ "", "Expect SUCCESS", "" ]
  --testOwnGrammar
  --checkerSucceed
  putStr $ unlines [ "", "Expect FAILURE", "" ]
  checkerFail

-- TODO use test framework like tasty

checkerSucceed :: IO ()
checkerSucceed =
  mapM_ (passFile <=< getDataFileName . (++ ".cf")) $ concat
    [ map ("test/check/succeed/" ++) $ concat
      [ [ "CMM"
        , "EmptyToken"
        , "EmptyCommentDelimiter"
        , "IntegerList"
        , "DuplicateRHS"
        , "NonUniformList"
        ]
      , map ("define/" ++)
        [ "ParameterShouldBeLowerCase"
        , "ShadowingParameter"
        , "ShadowedByParameter"
        ]
      ]
    , map ("examples/" ++)
      [ "Alfa/Alfa"
      , "C/C"
      , "C/C4"
      , "Calc"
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
  ((maybeRes, _), msgs) <- runBnfcArgs [ filename, "check"]
  mapM_ putStrLn msgs
  putStrLn $ "expected " ++ show expected ++ " got " ++ show maybeRes
  unless (isJust maybeRes == expected) exitFailure
