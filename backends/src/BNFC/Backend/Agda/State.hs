module BNFC.Backend.Agda.State where

import BNFC.CF
import BNFC.Interface.CompileOptions

import BNFC.Backend.Agda.Options
import BNFC.Backend.Common.AbstractSyntax
import BNFC.Backend.Haskell.Utilities.Utils

data AgdaBackendState = AgdaSt
  { globalOpt :: CompileOptions
  , agdaOpts :: AgdaBackendOptions
  , lexerParserTokens :: [Token]
  , hsAstRules :: AST
  , agdaAstRules :: [(Type, [(Label, [Type])])]
  , parserRules :: [ParserRuleGroup]
  , hsFunctions :: [(LabelName, Function)]
  , agdaFunctions :: [(LabelName, Function)]
  , tokens :: [(CatName, TokenDef)]
  }
