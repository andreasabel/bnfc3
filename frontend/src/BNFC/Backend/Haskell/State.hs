module BNFC.Backend.Haskell.State where

import BNFC.Backend.Common.AbstractSyntax
import BNFC.Backend.Haskell.Options
import BNFC.Backend.Haskell.Utilities.Utils
import BNFC.CF
import BNFC.Interface.GlobalOptions

data HaskellBackendState = HaskellSt
  { globalOpt :: GlobalOptions
  , haskellOpts :: HaskellBackendOptions
  , lexerParserTokens :: [Token]
  , astRules :: AST
  , parserRules :: [ParserRuleGroup]
  , functions :: [(LabelName, Function)]
  , tokens :: [(CatName, TokenDef)]
  }
