module BNFC.Backend.Latex.InitState where

import BNFC.Backend.Latex.State
import BNFC.Interface.GlobalOptions
import BNFC.Prelude

latexInitState :: GlobalOptions -> Except String LatexBackendState
latexInitState globalOpts = do
  return $ LatexSt globalOpts
