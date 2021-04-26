module BNFC.Backend.CommonInterface.OOPrinter where

import BNFC.CF

import BNFC.Prelude

import Prettyprinter

data OOPrinter = OOPrinter
  { header :: String
  , footer :: String
  , prRender :: String
  , prPrintData :: String
  , prEntryPoints :: EntryPoints -> String
  , prData :: ASTRules -> String
  , prRhs :: ASTRules -> String
  , prPrintCat :: String -> Either (Cat, Doc ()) String -> String
  , prPrintRule :: ASTRules -> String
  , prShowFun :: Cat -> String
  , prShowData :: ASTRules -> String
  , prShowRule :: ARuleRHS -> String
  , prShowCat :: String -> Either (Cat, Doc ()) String -> String -- Cat -> String
  }

-- make .c/.C and .h/.H files for C/CPP
type MakeFile = ASTRules -> String

type GenPrintVisitorList = ASTRules -> String
