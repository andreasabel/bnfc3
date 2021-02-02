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
  , _lbnfRules         :: Map Cat CatDef
       -- ^ Rules ordered by category.  To restore original order, use 'Position'.
  , _lbnfSignature     :: Map LabelName (WithPosition FunType)
       -- ^ Type for each AST constructor and defined function.
  , _lbnfEntryPoints   :: Map Cat (List1 Position)
       -- ^ Collection of entry points for parser,
       --   each with the position(s) where it was declared entry point.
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
  , _lbnfRules         = mempty
  , _lbnfSignature     = mempty
  , _lbnfEntryPoints   = mempty
  , _lbnfTokenDefs     = mempty
  , _lbnfKeywords      = mempty
  , _lbnfLineComments  = mempty
  , _lbnfBlockComments = mempty
  , _lbnfLayoutStart   = mempty
  , _lbnfLayoutStop    = mempty
  , _lbnfLayoutTop     = Nothing
  }

-- | A (non-token) category is defined by one or more rules.
--   These are stored as a stack, with last rule on top.  Reverse before processing!
type CatDef = List1 (WithPosition RuleBody)

-- | A token category is defined by a regular expression.

data TokenDef = TokenDef
  { positionToken :: PositionToken
      -- ^ Is it a @position token@?
  , regexToken    :: Regex
      -- ^ The defining regular expression.
  } deriving Show

-- | Keywords are non-empty 'trim'med strings.
--   Trimming happens since LBNF is a whitespace-insensitive formalism.
--   Should a future version of BNFC become whitespace sensitive,
--   we have to abstain from 'trim'ming keywords by default.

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

-- * Categories
---------------------------------------------------------------------------

type CatName = String
type Cat     = Cat' BaseCat

-- | Categories (non-terminals).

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

-- * Types (categories in AST)
---------------------------------------------------------------------------

-- | Types are categories without the precedences ('CoerceCat').

data Type
  = BaseType BaseCat  -- ^ Base category.
  | ListType Type     -- ^ List category.
  deriving (Eq, Ord, Show)

-- | Convert 'Cat' to 'Type', converting 'CoerceCat' to 'BaseCat'.

catToType :: Cat -> Type
catToType = \case
  Cat c         -> BaseType c
  ListCat c     -> ListType $ catToType c
  CoerceCat x _ -> BaseType $ BaseCat x

-- | Function type @t(t₁,...,tₙ)@ or @t₁ → ... → tₙ → t@.
data FunType = FunType
  { targetType :: Type    -- ^ Result type.
  , argTypes   :: [Type]  -- ^ Types of parameters, left to right.
  }
  deriving (Eq, Show)

-- * Labels
---------------------------------------------------------------------------

-- | Label names are nonempty strings.

type LabelName = String1

-- | LBNF rule label (AST constructor).

data Label
  = LId LabelName  -- ^ ordinary rule label (uppercase)
  | LDef LabelName -- ^ defined label (lowercase)
  -- No representation in AST:
  | LWild          -- ^ coercion @_@
  -- List labels, mapped to the list constructors of the target language.
  | LNil           -- ^ empty list @[]@
  | LCons          -- ^ list constructor @(:)@
  | LSg            -- ^ singleton list @(:[])@ ("robot gorilla")
  deriving (Eq, Ord, Show)

-- * Rule definition
---------------------------------------------------------------------------

-- | Element of a rule right hand side (rhs).

data Item
  = Terminal String1
      -- ^ Keyword or symbol (not represented in AST).
  | NTerminal Cat
      -- ^ Category (represented in AST).
  deriving (Eq, Show)

-- | The bare rhs of a rule.

type RHS = [Item]

-- | The rule (except lhs) with meta information.

data RuleBody = RuleBody
  { ruleOrigin    :: RuleOrigin  -- ^ A rule can also originate from pragmas.
  , ruleParseable :: Parseable   -- ^ @internal@ or parseable?
  , ruleLabel     :: Label       -- ^ The name of the rule.
  , ruleRHS       :: RHS         -- ^ Right hand side.
  }
  deriving (Eq, Show)

-- | The origin of a rule.

data RuleOrigin
  = FromOrdinary  -- ^ Ordinary LBNF rule.
  | FromRules     -- ^ Expanded from @rules@ pragma.
  | FromCoercion  -- ^ Expanded from @coercions@ pragma.
  | FromList      -- ^ Expanded from list pragma: @separator@ or @terminator@.
  deriving (Eq, Ord, Show)

-- * Flags etc.
---------------------------------------------------------------------------

-- | Is a rule relevant for the parser or only for the AST/printer?

data Parseable
  = Internal   -- ^ @internal@ rule (only for AST & printer)
  | Parseable  -- ^ ordinary rule (also for parser)
  deriving (Eq, Ord, Show)

-- | Does a token category carry position information?

data PositionToken
  = PositionToken     -- ^ from 'position token' pragma
  | NoPositionToken   -- ^ from ordinary 'token' pragma
  deriving (Eq, Ord, Show)

makeLenses ''LBNF

-- * Builtin categories
---------------------------------------------------------------------------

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

-- * Keywords
---------------------------------------------------------------------------

-- | All-whitespace strings (in particular, empty strings) give 'Nothing'.

parseKeyword :: String -> Maybe Keyword
parseKeyword s =
  case trim s of
    []   -> Nothing
    c:cs -> Just $ Keyword (c :| cs)
