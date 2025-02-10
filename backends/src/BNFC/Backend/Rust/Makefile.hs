module BNFC.Backend.Rust.Makefile where

import BNFC.Prelude

import BNFC.Backend.Rust.Utilities.Constraint
import BNFC.Interface.Backend

rustMakefile :: RustConstraint b => BackendExec b Result
rustMakefile = undefined