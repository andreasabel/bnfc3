module BNFC.Backend.Rust.Parser where

import BNFC.Prelude

import BNFC.Backend.Rust.Utilities.Constraint
import BNFC.Interface.Backend

rustParser :: RustConstraint b => BackendExec b Result
rustParser = undefined