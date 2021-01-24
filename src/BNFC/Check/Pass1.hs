{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE TemplateHaskell #-}

-- | First pass of processing a LBNF file.
--
-- - Find all the categories defined in a LBNF grammar.
-- - Complain about duplicate categories, e.g. defined both by rules and @list@ or @token@ pragmas.
-- - Drops errorneous definitions, returning a list of errors.
--   It is possible to continue into pass 2 with the remaining definitions,
--   should the user desire so (switch @--force@).
-- - Produces a map whose keys are the grammar categories parsed into 'ICat' intermediate format
--   and whose values are their first defining occurrences plus kind information.
--
-- This pass does not transform the list of parsed definitions into an intermediate format,
-- e.g. for saving the translations of category names to 'ICat'.
-- This could be done, but the translation is cheap and deterministic, so it can be repeated in pass 2.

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

-- | The monad for pass 1, manipulates 'Categories'.
type M = StateT Categories Check

-- | The state and result of pass1.
type Categories = Map ICat PCatKind

-- | The kind of a category definition.

data CatKind
  = KRules (List1 RuleKind)  -- ^ given by rules and/or 'rules' pragma
  | KList                    -- ^ given by 'separator' or 'terminator' pragma
  | KToken PositionToken     -- ^ given by 'token' pragma
  deriving (Show)

type PCatKind = WithPosition CatKind

-- | The kind of a rule definition.

data RuleKind
  = ROrdinary Parseable  -- ^ ordinary or 'internal' rule
  | RRules               -- ^ 'rules' pragma
  | RCoercion            -- ^ 'coercion' pragma
  deriving (Show)

-- * Pass 1 checker
---------------------------------------------------------------------------

-- | Check a whole grammar, swallowing errorneous definitions.

checkGrammar :: A.Grammar -> M [A.Def]
checkGrammar (A.Grammar _ defs) = catMaybes <$> mapM checkDef defs

-- | Check a definition.  Swallow it if it produces a recoverable error.

checkDef :: A.Def -> M (Maybe A.Def)
checkDef def =
  case def of
    A.Rule       (Just p) _ cat _        -> addCat p (ruleKind $ ROrdinary Parseable) cat
    A.Internal   (Just p) _ cat _        -> addCat p (ruleKind $ ROrdinary Internal ) cat
    A.Token      (Just p) x _            -> addCat p (KToken NoPositionToken) $ identifierToCat x
    A.PosToken   (Just p) x _            -> addCat p (KToken   PositionToken) $ identifierToCat x
    A.Separator  (Just p) nonempty cat s -> addListCat p cat
    A.Terminator (Just p) nonempty cat s -> addListCat p cat
    A.Delimiters (Just p) _ _ _ _ _      -> failure p DelimitersNotSupported
    A.Coercions  (Just p) x n            -> addCoercions p x n
    A.Rules      (Just p) x _            -> addCat p (ruleKind RRules) $ identifierToCat x
    -- Ignore these definitions forms in pass 1:
    A.Entryp{}     -> nop
    A.Function{}   -> nop
    -- Lexer stuff:
    A.Comment{}    -> nop
    A.Comments{}   -> nop
    A.Layout{}     -> nop
    A.LayoutStop{} -> nop
    A.LayoutTop{}  -> nop
    -- position cannot be Nothing
    A.Rule       Nothing _ _ _     -> undefined
    A.Internal   Nothing _ _ _     -> undefined
    A.Token      Nothing _ _       -> undefined
    A.PosToken   Nothing _ _       -> undefined
    A.Separator  Nothing _ _ _     -> undefined
    A.Terminator Nothing _ _ _     -> undefined
    A.Delimiters Nothing _ _ _ _ _ -> undefined
    A.Coercions  Nothing _ _       -> undefined
    A.Rules      Nothing _ _       -> undefined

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

  lookupCat :: ICat -> M (Maybe PCatKind)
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
