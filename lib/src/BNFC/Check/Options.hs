module BNFC.Check.Options where

import BNFC.Prelude

-- | Options for the LBNF check
data CheckOptions = CheckOptions
  { coListPragmasDefaultRight :: Bool
  -- ^ Whether to default to right associativity for list pragmas
  , coKeepFirstCollision :: Bool
  -- ^ In case of two labels/constructors with the same name (which is permitted),
  -- whether to keep the first (instead of the last) one in AST/Printer
  }
  deriving (Eq, Show)

-- | A sensible set of default options
defaultCheckOptions :: CheckOptions
defaultCheckOptions =
  CheckOptions
    { coListPragmasDefaultRight = True
    , coKeepFirstCollision = True
    }
