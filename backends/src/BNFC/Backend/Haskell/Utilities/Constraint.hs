module BNFC.Backend.Haskell.Utilities.Constraint where

import BNFC.Interface.Backend

import BNFC.Backend.Haskell.Options
import BNFC.Backend.Haskell.State

type HaskellConstraint b =
  (Backend b, HaskellBackendOptions ~ BackendOptions b, HaskellBackendState ~ BackendState b)
