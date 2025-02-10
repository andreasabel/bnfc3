module BNFC.Backend.Rust.Printer where

import BNFC.Prelude

import BNFC.Backend.Rust.Utilities.Constraint
import BNFC.Interface.Backend

rustPrinter :: RustConstraint b => BackendExec b Result
rustPrinter = undefined