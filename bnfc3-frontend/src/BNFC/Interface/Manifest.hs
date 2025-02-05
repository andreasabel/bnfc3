module BNFC.Interface.Manifest (Manifest (..), BackendKind (..)) where

import BNFC.Prelude (String)

data Manifest = Manifest
  { name :: String
  , invokeBy :: String
  , description :: String
  , kind :: [BackendKind]
  }

data BackendKind = Parser | Lexer | Documentation | Other
