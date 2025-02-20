module BNFC.Backend.Rust.State where

import BNFC.CF (Symbol)
import BNFC.Prelude

data RustBackendState = RustSt
  { rustSymbols :: Map Symbol Text1
  }
