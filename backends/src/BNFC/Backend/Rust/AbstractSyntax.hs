module BNFC.Backend.Rust.AbstractSyntax where

import BNFC.Interface
import BNFC.Prelude

import BNFC.Backend.Rust.Utilities.Constraint

rustAbstractSyntax :: RustConstraint b => BackendExec b FileOutputs
rustAbstractSyntax = pure []
