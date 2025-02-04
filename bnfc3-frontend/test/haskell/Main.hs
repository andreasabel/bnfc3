{-# LANGUAGE NoImplicitPrelude #-}

module Main where

import BNFC.Prelude

import Test.Tasty

import Paths_BNFC3 (getDataDir)

import Utils

main :: IO ()
main = do
  dir <- getDataDir
  defaultMain (tests dir)

tests :: FilePath -> TestTree
tests dir =
  testGroup
    "Tests"
    [ abstractSyntax dir
    , abstractSyntaxFunctor dir
    , abstractSyntaxGadt dir
    , layout dir
    , lexer dir
    , parser dir
    , parserFunctor dir
    , template dir
    , templateFunctor dir
    , templateGadt dir
    ]

abstractSyntax :: FilePath -> TestTree
abstractSyntax dir =
  testGroup "Abstract Syntax"
    $ map (checkFile dir "abs" "Abs" "hs" []) examples

abstractSyntaxFunctor :: FilePath -> TestTree
abstractSyntaxFunctor dir =
  testGroup "Abstract Syntax --functor"
    $ map (checkFile dir "absFunctor" "Abs" "hs" ["--functor"]) examples

abstractSyntaxGadt :: FilePath -> TestTree
abstractSyntaxGadt dir =
  testGroup "Abstract Syntax --gadt"
    $ map (checkFile dir "absGadt" "Abs" "hs" ["--gadt"]) examples

layout :: FilePath -> TestTree
layout dir =
  testGroup "Layout"
    $ map (checkFile dir "layout" "Layout" "hs" []) examples

lexer :: FilePath -> TestTree
lexer dir =
  testGroup "Lexer"
    $ map (checkFile dir "lexer" "Lex" "x" []) examples

parser :: FilePath -> TestTree
parser dir =
  testGroup "Parser"
    $ map (checkFile dir "parser" "Par" "y" []) examples

parserFunctor :: FilePath -> TestTree
parserFunctor dir =
  testGroup "Parser --functor"
    $ map (checkFile dir "parserFunctor" "Par" "y" ["--functor"]) examples

template :: FilePath -> TestTree
template dir =
  testGroup "Template"
    $ map (checkFile dir "template" "Skel" "hs" []) examples

templateFunctor :: FilePath -> TestTree
templateFunctor dir =
  testGroup "Template -- functor"
    $ map (checkFile dir "templateFunctor" "Skel" "hs" ["--functor"]) examples

templateGadt :: FilePath -> TestTree
templateGadt dir =
  testGroup "Template --gadt"
    $ map (checkFile dir "templateGadt" "Skel" "hs" ["--gadt"]) examples
