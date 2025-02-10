module BNFC.Backend.Rust.InitState where

import BNFC.Interface.Backend
import BNFC.Prelude
import Data.Map qualified as Map

import BNFC.Backend.Rust.State
import BNFC.Backend.Rust.Utilities.Constraint

rustInitState :: RustConstraint b => BackendEnv b -> Except String (BackendState b)
rustInitState _ = pure $ RustSt Map.empty
