module BNFC.Backend.Haskell.State where

import BNFC.CF

import BNFC.Backend.Common.AbstractSyntax
import BNFC.Backend.Haskell.Utilities.Utils

data HaskellBackendState = HaskellSt
  { lexerParserTokens :: [Token]
  , astRules :: AST
  , parserRules :: [ParserRuleGroup]
  , functions :: [(LabelName, Function)]
  , tokens :: [(CatName, TokenDef)]
  }
