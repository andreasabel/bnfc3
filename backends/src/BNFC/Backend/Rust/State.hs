module BNFC.Backend.Rust.State where

import BNFC.CF (Symbol)
import BNFC.Prelude

import BNFC.Backend.Rust.Utilities.Abs

data RustBackendState = RustSt
  { rustSymbols :: Map Symbol Text1
  , rustAbs :: RustAbs
  }
