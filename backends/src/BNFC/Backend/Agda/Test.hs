module BNFC.Backend.Agda.Test where

import BNFC.Interface
import BNFC.Prelude

import BNFC.Backend.Agda.Options
import BNFC.Backend.Agda.State
import BNFC.Backend.Agda.Utilities.Utils (AgdaConstraint)
import BNFC.Backend.Haskell.Options (TokenText (..))
import BNFC.Backend.Haskell.Test (cf2test)
import BNFC.Backend.Haskell.Utilities.Utils

agdaParserTest
  :: AgdaConstraint b
  => BackendExec b FileOutputs
agdaParserTest = do
  lbnf <- asks envLbnf
  st <- get
  let cfName = takeBaseName $ optInput $ globalOpt st
      inDirectory = inDir $ agdaOpts st
      nSpace = nameSpace $ agdaOpts st
      test = cf2test lbnf cfName TextToken inDirectory nSpace
  return [FileContents (mkFilePath inDirectory nSpace cfName "Test" "hs") (pack test)]
