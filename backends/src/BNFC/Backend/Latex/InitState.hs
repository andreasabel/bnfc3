module BNFC.Backend.Latex.InitState where

import BNFC.Interface.GlobalOptions
import BNFC.Prelude

import BNFC.Backend.Latex.State

latexInitState :: GlobalOptions -> Except String LatexBackendState
latexInitState globalOpts = do
  return $ LatexSt globalOpts
