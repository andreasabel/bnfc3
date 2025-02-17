module BNFC.Backend.Rust.State where

import BNFC.CF (Symbol)
import BNFC.Interface
import BNFC.Prelude

data RustBackendState = RustSt
  { symbols :: Map Symbol Text1
  }
