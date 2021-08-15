module BNFC.Backend.Haskell.State where

import BNFC.CF

import BNFC.Prelude

import BNFC.Options.GlobalOptions

import BNFC.Backend.Haskell.Options

import BNFC.Backend.Haskell.Utilities.Lexer

data HaskellBackendState = HaskellSt
  { globalOpt :: GlobalOptions
  , haskellOpts :: HaskellBackendOptions
  , tokens :: [Token]
  , tokenText :: TokenText
  , processedASTRrules :: [(Type, [(Label, ([Type], Map Integer ARHS))])]
  , sortedFunctions :: [(LabelName,Function)]
  , sortedTokens :: [(CatName,TokenDef)]
  }
