module BNFC.Interface.Manifest (Manifest (..), BackendKind (..)) where

import BNFC.Prelude

data Manifest = Manifest
  { name :: Text
  , commandName :: Text
  , description :: Text
  , kind :: [BackendKind]
  }

data BackendKind = Parser | Lexer | Documentation | Other deriving (Eq, Show)
