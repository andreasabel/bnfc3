module BNFC.Backend.Rust.Utilities.Constraint where

import BNFC.Interface.Backend

import BNFC.Backend.Rust.Options
import BNFC.Backend.Rust.State

type RustConstraint b =
  (Backend b, RustBackendOptions ~ BackendOptions b, RustBackendState ~ BackendState b)
