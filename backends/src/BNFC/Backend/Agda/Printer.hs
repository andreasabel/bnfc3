module BNFC.Backend.Agda.Printer where

import BNFC.CF
import BNFC.Interface.Backend
import BNFC.Interface.CompileOptions
import BNFC.Prelude
import Data.Map qualified as Map

import BNFC.Backend.Agda.Options
import BNFC.Backend.Agda.State
import BNFC.Backend.Agda.Utilities.Utils (AgdaConstraint)
import BNFC.Backend.Common.AbstractSyntax
import BNFC.Backend.Haskell.Options (TokenText (..))
import BNFC.Backend.Haskell.Printer (cf2printer)
import BNFC.Backend.Haskell.Utilities.Utils

agdaPrinter
  :: AgdaConstraint b
  => BackendExec b Result
agdaPrinter = do
  lbnf <- asks envLbnf
  st <- get
  let cfName = takeBaseName $ optInput $ globalOpt st
      inDirectory = inDir $ agdaOpts st
      nSpace = nameSpace $ agdaOpts st
      fNames = toList <$> Map.keys (_lbnfFunctions lbnf)
      rules = filterRules fNames $ hsAstRules st
      tks = tokens st
      funct = functor $ agdaOpts st
      prettyPrinter = cf2printer lbnf cfName inDirectory nSpace False rules tks funct TextToken
  return [(mkFilePath inDirectory nSpace cfName "Print" "hs", prettyPrinter)]

filterRules
  :: [String]
  -> [(Type, [(Label, ([Type], (Integer, ARHS)))])]
  -> [(Type, [(Label, ([Type], (Integer, ARHS)))])]
filterRules fNames rules =
  filter
    (\(_, l) -> not (null l))
    (second (filterLabelsPrinter fNames) <$> rules)

-- -- Functions names.
-- fNames :: [String]
-- fNames = toList <$> Map.keys (_lbnfFunctions lbnf)
