module BNFC.Backend.Rust.Printer where

import BNFC.Interface
import BNFC.Prelude

import BNFC.Backend.Rust.Utilities.Types

rustPrinter :: RustConstraint b => BackendExec b FileOutputs
rustPrinter = pure []
