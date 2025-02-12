module BNFC.Interface.Manifest (Manifest (..), BackendKind (..)) where

import BNFC.Prelude

data Manifest = Manifest
  { name :: String
  , commandName :: String
  , description :: String
  , kind :: [BackendKind]
  }

data BackendKind = Parser | Lexer | Documentation | Other deriving (Eq, Show)
