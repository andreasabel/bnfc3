module BNFC.Backend.CommonInterface.LexerSpecification where

import BNFC.CF

import BNFC.Prelude

import BNFC.Types.Regex

import Prettyprinter

data LexerSpecification = LexerSpec
  { prelude :: String
  , macros :: String
  , lexerSymbols :: KeywordUses -> String
  , lexStrings :: String -> String -> String -> [String]
  , lexChars :: String -> String -> [String]
  , printRegex :: Regex -> String
  , lexComments :: Doc ()
  , restOfFlex :: Maybe String -> TokenDefs -> KeywordUses -> String
  , render :: String
  , userCode :: String
  }
