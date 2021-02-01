{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE TemplateHaskell #-}

-- | The internal representation of LBNF grammars.
--
-- Pragmas have been desugared as far as possible.

module BNFC.CF where

import BNFC.Prelude
import qualified Data.Map as Map

import Lens.Micro.TH (makeLenses)

import BNFC.Types.Position
import BNFC.Types.Regex

-- | The internal representation of a LBNF grammar.
--
-- The name is an abbreviation of Context-Free (Grammar).

data LBNF = LBNF
  { -- cfgCats :: Map CatName Cat
  foo :: Int
  , _lbnfEntryPoints   :: Map Cat (List1 Position)
  , _lbnfTokenDefs     :: Map CatName (WithPosition TokenDef)
       -- ^ User-defined token categories.
  , _lbnfKeywords      :: KeywordUses
       -- ^ Keywords and their occurrences in rhss. Computed by pass 1.
  , _lbnfLineComments  :: Map Position LineComment
       -- ^ Line comment pragmas by position, e.g. @comment "--"@.
  , _lbnfBlockComments :: Map Position BlockComment
       -- ^ Block comment pragmas by position, e.g. @comment "{-" "-}"@.
  , _lbnfLayoutStart   :: LayoutKeywords
       -- ^ @layout@ start keywords with the pragma position.
       --   Keywords are members of '_lbnfKeywords'.
  , _lbnfLayoutStop    :: LayoutKeywords
       -- ^ @layout stop@ keywords with the pragma position.
       --   Disjoint from '_lbnfLayout'.
       --   Keywords are members of '_lbnfKeywords'.
  , _lbnfLayoutTop     :: Maybe Position
       -- ^ 'Position' of @layout toplevel@, if present.
  }
  deriving Show

initLBNF :: LBNF
initLBNF = LBNF
  { foo = 0
  , _lbnfEntryPoints   = mempty
  , _lbnfTokenDefs     = mempty
  , _lbnfKeywords      = mempty
  , _lbnfLineComments  = mempty
  , _lbnfBlockComments = mempty
  , _lbnfLayoutStart   = mempty
  , _lbnfLayoutStop    = mempty
  , _lbnfLayoutTop     = Nothing
  }

data TokenDef = TokenDef
  { positionToken :: PositionToken
      -- ^ Is it a @position token@?
  , regexToken    :: Regex
      -- ^ The defining regular expression.
  } deriving Show

-- | Keywords are non-empty strings.

newtype Keyword = Keyword { theKeyword :: List1 Char }
  deriving (Eq, Ord)

instance Show Keyword where
  showsPrec i (Keyword (c:|s)) = showString "Data.List.NonEmpty.fromList" . shows (c:s)
    -- TODO: parentheses

type KeywordUses    = Map Keyword (List1 Position)
type LayoutKeywords = Map Keyword Position

newtype LineComment = LineComment String
  deriving (Show)
data BlockComment = BlockComment String String
  deriving (Show)

-- newtype LayoutKeyword = LayoutKeyword String
-- newtype LayoutStop    = LayoutStop String

type CatName = String
type Cat     = Cat' BaseCat

data Cat' a
  = Cat a
      -- ^ Base category, e.g. @Ident@, @Exp@.
  | ListCat (Cat' a)
      -- ^ List non-terminals, e.g., @[Ident]@, @[Exp]@, @[Exp1]@.
  | CoerceCat CatName Integer
       -- ^ E.g. @Exp1@, @Exp2@.
  deriving (Eq, Ord, Show)

data BaseCat
  = BuiltinCat BuiltinCat
      -- ^ @Char@, @Double@, @Integer@, @String@.
  | TokenCat CatName
      -- ^ @Ident@ or user-defined @token@ category.
  | BaseCat  CatName
      -- ^ Base category defined by CFG, like @Exp@.
  deriving (Eq, Ord, Show)

-- | Built-in token categories with special token representation.

data BuiltinCat
  = BChar    -- ^ @Char@
  | BDouble  -- ^ @Double@
  | BInteger -- ^ @Integer@
  | BString  -- ^ @String@
  deriving (Eq, Ord, Show, Bounded, Enum)

-- | Categories (non-terminals).

data Parseable
  = Internal   -- ^ @internal@ rule (only for AST & printer)
  | Parseable  -- ^ ordinary rule (also for parser)
  deriving (Eq, Ord, Show)

-- | Does a token category carry position infomration?

data PositionToken
  = PositionToken     -- ^ from 'position token' pragma
  | NoPositionToken   -- ^ from ordinary 'token' pragma
  deriving (Eq, Ord, Show)

makeLenses ''LBNF

-- builtinCats :: [(String,BuiltinCat)]
-- builtinCats = Map.fromList
--   [ ("Char"   , BChar   )
--   , ("Double" , BDouble )
--   , ("Integer", BInteger)
--   , ("String" , BString )
--   ]

builtinCats :: [(BuiltinCat, String)]
builtinCats = map (\ b -> (b, printBuiltinCat b)) [minBound..maxBound]

printBuiltinCat :: BuiltinCat -> String
printBuiltinCat = \case
  BChar    -> "Char"
  BDouble  -> "Double"
  BInteger -> "Integer"
  BString  -> "String"

parseBuiltinCat :: String -> Maybe BuiltinCat
parseBuiltinCat = (`Map.lookup` dict)
  where
  dict = Map.fromList $ map swap builtinCats
