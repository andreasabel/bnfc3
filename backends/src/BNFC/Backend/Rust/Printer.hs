module BNFC.Backend.Rust.Printer where

import BNFC.Interface
import BNFC.Prelude

import BNFC.Backend.Rust.Utilities.Constraint

rustPrinter :: RustConstraint b => BackendExec b FileOutputs
rustPrinter = pure []
