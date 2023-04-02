module BNFC.Backend.Haskell.InitState where

import BNFC.Prelude

import BNFC.CF

import BNFC.Backend.Haskell.Options
import BNFC.Backend.Haskell.State
import BNFC.Backend.Haskell.Utilities.InitState

import BNFC.Options.GlobalOptions

haskellInitState :: LBNF -> GlobalOptions -> HaskellBackendOptions -> Except String HaskellBackendState
haskellInitState lbnf globalOpts hsOpts = 
  return $
    HaskellSt
      globalOpts
      hsOpts
      (getTokens lbnf)
      (processRules (_lbnfASTRulesAP lbnf))
      (processParserRules (_lbnfParserRules lbnf))
      (processFunctions (_lbnfFunctions  lbnf))
      (sortTokens (_lbnfTokenDefs lbnf))
