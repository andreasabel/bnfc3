module BNFC.Backend.Haskell.State where

import BNFC.CF
import BNFC.Interface.CompileOptions

import BNFC.Backend.Common.AbstractSyntax
import BNFC.Backend.Haskell.Options
import BNFC.Backend.Haskell.Utilities.Utils

data HaskellBackendState = HaskellSt
  { globalOpt :: CompileOptions
  , haskellOpts :: HaskellBackendOptions
  , lexerParserTokens :: [Token]
  , astRules :: AST
  , parserRules :: [ParserRuleGroup]
  , functions :: [(LabelName, Function)]
  , tokens :: [(CatName, TokenDef)]
  }
