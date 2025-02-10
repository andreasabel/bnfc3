module BNFC.Backend.Rust.InitState where

import BNFC.Prelude

import BNFC.Backend.Rust.Utilities.Constraint
import BNFC.Interface.Backend

rustInitState :: RustConstraint b => BackendEnv b -> Except String (BackendState b)
rustInitState = undefined
