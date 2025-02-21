module BNFC.Backend.Rust.Parser where

import BNFC.Interface
import BNFC.Prelude

import BNFC.Backend.Rust.Utilities.Types

rustParser :: RustConstraint b => BackendExec b FileOutputs
rustParser = pure []
