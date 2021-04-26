module BNFC.Backend.CommonInterface.FunctionalAbstractSyntax where

import BNFC.CF

import Prettyprinter

data AbsFunctional = AbsF
  { datas :: LBNF -> Doc ()
  , tokens :: LBNF -> Doc ()
  , funs :: LBNF -> Doc ()
  }
