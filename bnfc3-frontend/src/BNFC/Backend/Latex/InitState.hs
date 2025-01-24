module BNFC.Backend.Latex.InitState where

import BNFC.Prelude

import BNFC.Backend.Latex.State
import BNFC.Options.GlobalOptions

latexInitState :: GlobalOptions -> Except String LatexBackendState
latexInitState globalOpts = do
  return $ LatexSt globalOpts
