module BNFC.Backend.Rust.Parser where

import BNFC.Interface
import BNFC.Prelude

import BNFC.Backend.Rust.Options
import BNFC.Backend.Rust.Utilities.Convert
import BNFC.Backend.Rust.Utilities.Lin
import BNFC.Backend.Rust.Utilities.Types

rustParser :: RustConstraint b => BackendExec b FileOutputs
rustParser = do
  parserBinding <- genParserBinding >>= lin
  crate <- asks $ parserCrateName . envBackendOpts
  return $ [FileContents (crate </> "src" </> "grammar.lalrpop") parserBinding]
