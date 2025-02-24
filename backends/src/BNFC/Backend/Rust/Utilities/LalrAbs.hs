module BNFC.Backend.Rust.Utilities.LalrAbs where

import BNFC.CF (PositionToken)
import BNFC.Interface
import BNFC.Prelude
import BNFC.Types.Position
import Data.Map qualified as Map
import Data.Set qualified as Set

import BNFC.Backend.Rust.Options
import BNFC.Backend.Rust.State
import BNFC.Backend.Rust.Utilities.Abs
import BNFC.Backend.Rust.Utilities.Text
import BNFC.Backend.Rust.Utilities.Types

-- | TokenRef is a way to reference a token in LALRPop, that is,
-- a Rust string literal (raw or not). Note that if a raw string is used once,
-- non-raw strings can't be used for the same reference.
newtype TokenRef = TokenRef Text deriving (Eq, Ord)

instance AsText TokenRef where
  asText (TokenRef t) = t

data Lalrpop = Lalrpop
  { lalrImports :: [Text]
  , lalrVars :: [(Ident, Type)]
  , lalrCategories :: [LalrCategory]
  , lalrParserBinding :: ParserBinding
  }

data LalrCategory = LalrCategory
  { catName :: Ident
  , catType :: Ident
  , clauses :: [Clause]
  , public :: Bool
  }

data Clause
  = Clause
      { clauseLhs :: [LhsItem]
      , callRhs :: Text
      , rhsExtras :: [Ident]
      }
  | CoerceClause [LhsItem]

data LhsItem = CapturedToken TokenRef | NonCapturedToken TokenRef | LhsCat Ident

data ParserBinding = ParserBinding
  { symbolsAndKeywords :: Map TokenRef Text
  -- ^ Symbols and keywords in the way they are denoted in the grammar, mapped to their lexer name
  , builtinTokens :: Set BoundBuiltinCat
  -- ^ The builtin tokens that are used
  , customTokens :: Map Text PositionToken
  -- ^ The custom tokens, which maps from their names (not their TokenRefs) since the names are also
  -- used for the lexer token name
  }

data BoundBuiltinCat
  = BoundChar
  | BoundString
  | BoundInteger IntRepr
  | BoundDouble FloatRepr
  deriving (Eq, Ord, Show)
