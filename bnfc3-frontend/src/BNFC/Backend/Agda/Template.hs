module BNFC.Backend.Agda.Template where

import BNFC.Prelude
import BNFC.CF
import BNFC.Options.GlobalOptions

import BNFC.Backend.Agda.Options
import BNFC.Backend.Agda.State
import BNFC.Backend.CommonInterface.Backend
import BNFC.Backend.Common.AbstractSyntax
import BNFC.Backend.Haskell.Template (cf2template)
import BNFC.Backend.Haskell.Utilities.Utils

agdaTemplate :: LBNF -> State AgdaBackendState Result
agdaTemplate lbnf = do
  st <- get
  let
    cfName      = takeBaseName $ optInput $ globalOpt st
    rules       = filterASTRules lbnf $ hsAstRules st
    tokensNames = fst <$> tokens st
    inDirectory = inDir $ agdaOpts st
    nSpace      = nameSpace $ agdaOpts st
    funct       = functor $ agdaOpts st
    template    = cf2template rules tokensNames cfName inDirectory nSpace funct
  return [(mkFilePath inDirectory nSpace cfName "Skel" "hs", template)]
