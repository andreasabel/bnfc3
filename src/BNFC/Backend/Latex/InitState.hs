module BNFC.Backend.Latex.InitState where

import BNFC.Backend.Latex.State

import BNFC.CF

import BNFC.Options.GlobalOptions

import BNFC.Prelude

import Control.Monad.Except

latexInitState :: GlobalOptions -> Except String LatexBackendState
latexInitState globalOpts = do
  return $ LatexSt globalOpts
