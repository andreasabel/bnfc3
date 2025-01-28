module BNFC.Backend.CommonInterface.Manifest (Manifest (..), BackendKind (..)) where

import BNFC.Prelude (String)

data Manifest = Manifest
  { name :: String,
    description :: String,
    kind :: [BackendKind]
  }

data BackendKind = Parser | Lexer | Documentation | Other
