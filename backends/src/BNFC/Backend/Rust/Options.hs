module BNFC.Backend.Rust.Options where

import BNFC.Prelude

data RustBackendOptions = RustOpts
  { parserCrateName :: Text
  , testParserCrateName :: Text
  }
