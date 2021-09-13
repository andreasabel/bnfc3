module BNFC.Backend.Haskell.Makefile where

import BNFC.Prelude

import BNFC.Backend.CommonInterface.Backend

import BNFC.Backend.Haskell.State ( HaskellBackendState )

import BNFC.CF

import Control.Monad.State

haskellmakefile :: LBNF -> State HaskellBackendState Result
haskellmakefile lbnf = do
  return []
