module BNFC.Backend.Latex.State where

import BNFC.Interface.GlobalOptions

newtype LatexBackendState = LatexSt {globalOpt :: GlobalOptions}
