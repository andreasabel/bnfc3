module BNFC.Backend.Rust.Makefile where

import BNFC.Interface
import BNFC.Prelude

import BNFC.Backend.Rust.Utilities.Constraint

rustMakefile :: RustConstraint b => BackendExec b FileOutputs
rustMakefile = pure []
