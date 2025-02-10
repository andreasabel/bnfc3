module BNFC.Backend.Rust.InitState where

import BNFC.Interface.Backend
import BNFC.Prelude

import BNFC.Backend.Rust.Utilities.Constraint

rustInitState :: RustConstraint b => BackendEnv b -> Except String (BackendState b)
rustInitState = undefined
