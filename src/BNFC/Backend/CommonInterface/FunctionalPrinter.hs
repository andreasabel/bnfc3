module BNFC.Backend.CommonInterface.FunctionalPrinter where

import BNFC.CF

import BNFC.Prelude

import Prettyprinter

data FunctionalPrinter = FPrinter
  { prologue :: Doc ()
  , builtininstances :: [BuiltinsRules]
  , tokensinstances :: Doc ()
  , printInstances :: Doc ()
  }

data BuiltinsRules = Builtinsrules
  { charRule :: LBNF -> Doc ()
  , stringRule :: LBNF -> Doc ()
  , integerRule :: LBNF -> Doc ()
  , doubleRule :: LBNF -> Doc ()
  }
