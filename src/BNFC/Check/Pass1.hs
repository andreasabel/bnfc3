{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE TemplateHaskell #-}

-- | First pass of processing a LBNF file.
--
-- - Find all the categories defined in a LBNF grammar.
-- - Complain about duplicate categories.

module BNFC.Check.Pass1 where

import BNFC.Prelude
import Lens.Micro.TH (makeLenses)
import qualified Data.Map as Map

import qualified BNFC.Abs as A
import BNFC.Abs (HasPosition(..))
import BNFC.CF
import BNFC.Types.Position

import BNFC.Check.Monad

-- | Entry point for pass 1.

grammarCategories :: A.Grammar -> Check ([A.Def], Categories)
grammarCategories grammar = runStateT (checkGrammar grammar) mempty

type M = StateT Categories Check

type Categories = Map ICat PCatKind

type PCatKind = WithPosition CatKind
data CatKind
  = KRules (List1 RuleKind)  -- ^ given by rules and/or 'rules' pragma
  | KList   -- ^ given by 'separator' or 'terminator' pragma
  | KToken Bool  -- ^ given by 'token' definition

data RuleKind
  = ROrdinary Parseable  -- ^ ordinary or 'internal' rule
  | RRules              -- ^ 'rules' pragma
  | RCoercion           -- ^ 'coercion' pragma

-- * Pass 1 checker
---------------------------------------------------------------------------

checkGrammar :: A.Grammar -> M [A.Def]
checkGrammar (A.Grammar _ defs) = catMaybes <$> mapM checkDef defs

-- | Swallow errorneous definitions.
checkDef :: A.Def -> M (Maybe A.Def)
checkDef def =
  case def of
    A.Rule       p _ cat _        -> addCat p (ruleKind $ ROrdinary Parseable) cat
    A.Internal   p _ cat _        -> addCat p (ruleKind $ ROrdinary Internal ) cat
    A.Token      p x _            -> addCat p (KToken False) $ identifierToCat x
    A.PosToken   p x _            -> addCat p (KToken True ) $ identifierToCat x
    A.Separator  p nonempty cat _ -> addListCat p cat
    A.Terminator p nonempty cat _ -> addListCat p cat
    A.Delimiters p _ _ _ _ _      -> failure p DelimitersNotSupported
    A.Coercions  p x n            -> addCoercions p x n
    A.Rules      p x _            -> addCat p (ruleKind RRules) $ identifierToCat x
    -- Ignore these definitions forms in pass 1:
    A.Entryp{}     -> nop
    A.Function{}   -> nop
    -- Lexer stuff:
    A.Comment{}    -> nop
    A.Comments{}   -> nop
    A.Layout{}     -> nop
    A.LayoutStop{} -> nop
    A.LayoutTop{}  -> nop

  where
  nop = return $ Just def
  keep = (Just def <$)
  skip = (Nothing <$)
  failure p err = skip $ atPosition p $ recoverableError err

  addListCat ap acat  = addCat' (toPosition ap) KList (ListCat $ parseCat acat)
  addCat ap kind acat = addCat' (toPosition ap) kind (parseCat acat)
  addCat' p kind cat = do
    lookupCat cat >>= \case
      Nothing -> storeCat kind
      Just (WithPosition pold old) -> do
        case mergeKind old kind of
          Right new -> storeCat new
          Left ()   -> failure p $ IncompatibleDefinition cat pold
    where
    storeCat kind = keep $ modify $ Map.insert cat $ WithPosition p kind

  addCoercions p (A.Identifier (_, x)) n = do
    case parseCoerceCat x of
      Cat y       -> keep $ do
        forM [1..n] $ \ i ->
          addCat' (toPosition p) (ruleKind RCoercion) $ CoerceCat y i
      CoerceCat{} -> failure p CoercionsOfCoerceCat
      ListCat{}   -> undefined

  -- lookupCat :: ICat -> M (Maybe CatInfo)
  lookupCat cat = Map.lookup cat <$> get

-- * Utilities
---------------------------------------------------------------------------

ruleKind :: RuleKind -> CatKind
ruleKind k = KRules $ k :| []

mergeKind :: CatKind -> CatKind -> Either () CatKind
mergeKind = curry $ \case
  (KRules rs1, KRules rs2) -> Right $ KRules $ rs1 <> rs2
  _ -> Left ()

parseCat :: A.Cat -> ICat
parseCat = \case
  A.ListCat _ c                   -> ListCat $ parseCat c
  A.IdCat _ (A.Identifier (_, x)) -> parseCoerceCat x

parseCoerceCat :: String -> ICat
parseCoerceCat x
    | null ds   = Cat c
    | otherwise = CoerceCat c $ read ds
  where
  (ds, c) = spanEnd isDigit x

identifierToCat :: A.Identifier -> A.Cat
identifierToCat x = A.IdCat (hasPosition x) x


-- * Trash
---------------------------------------------------------------------------

data WithDefinition a = WithDefinition
  { wdDef   :: A.Def
  , wdThing :: a
  }
  deriving (Show, Functor, Foldable, Traversable)

type PCatOrigin = WithPosition CatOrigin
data CatOrigin
  = ORule   -- ^ ordinary or 'internal' rule
  | ORules  -- ^ 'rules' pragma
  | OList   -- ^ 'separator' or 'terminator' pragma
  | OToken  -- ^ 'token' definition (exclusive)
  deriving (Eq, Ord, Show)

type PDCatKind = WithPosition (WithDefinition CatKind)


data CatInfo = CatInfo
  { _catParsable :: Parseable
      -- ^ Does this category have at least one parseable rule?
  , _catOrigins  :: [PCatOrigin]
      -- ^ Where is this category defined?
      --   For ordinary categories, list of definitions that populate the category.
  } deriving Show
makeLenses ''CatInfo
