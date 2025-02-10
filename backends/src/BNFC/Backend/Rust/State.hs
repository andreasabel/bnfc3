module BNFC.Backend.Rust.State where

import BNFC.CF (Symbol)
import BNFC.Interface.Backend
import BNFC.Prelude

data RustBackendState = RustSt
  { symbols :: Map Symbol Text1
  }
