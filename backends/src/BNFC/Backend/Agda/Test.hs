module BNFC.Backend.Agda.Test where

import BNFC.Interface.Backend
import BNFC.Interface.CompileOptions
import BNFC.Prelude

import BNFC.Backend.Agda.Options
import BNFC.Backend.Agda.State
import BNFC.Backend.Agda.Utilities.Utils (AgdaConstraint)
import BNFC.Backend.Haskell.Options (TokenText (..))
import BNFC.Backend.Haskell.Test (cf2test)
import BNFC.Backend.Haskell.Utilities.Utils

agdaParserTest
  :: AgdaConstraint b
  => BackendExec b Result
agdaParserTest = do
  lbnf <- asks envLbnf
  st <- get
  let cfName = takeBaseName $ optInput $ globalOpt st
      inDirectory = inDir $ agdaOpts st
      nSpace = nameSpace $ agdaOpts st
      test = cf2test lbnf cfName TextToken inDirectory nSpace
  return [(mkFilePath inDirectory nSpace cfName "Test" "hs", test)]
