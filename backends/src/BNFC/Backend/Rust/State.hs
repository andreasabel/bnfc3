module BNFC.Backend.Rust.State where

import BNFC.CF (Symbol)
import BNFC.Prelude

import BNFC.Backend.Rust.Utilities.Abs
import BNFC.Backend.Rust.Utilities.Mod

data RustBackendState = RustSt
  { rustSymbols :: Map Symbol Text1
  , rustMods :: Set Mod
  , rustAbs :: RustAbs
  }
