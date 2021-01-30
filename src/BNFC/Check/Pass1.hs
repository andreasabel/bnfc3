{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE TemplateHaskell #-}

-- | First pass of processing a LBNF file.
--
-- - Find all the categories defined in a LBNF grammar.
--
-- - Complain about duplicate categories, e.g. defined both by rules and @list@ or @token@ pragmas.
--
-- - Drops errorneous definitions, returning a list of errors.
--   It is possible to continue into pass 2 with the remaining definitions,
--   should the user desire so (switch @--force@).
--
-- - Produces a map whose keys are the grammar categories parsed into 'ICat' intermediate format
--   and whose values are their first defining occurrences plus kind information.
--
-- This pass does not transform the list of parsed definitions into an intermediate format,
-- e.g. for saving the translations of category names to 'ICat'.
-- This could be done, but the translation is cheap and deterministic, so it can be repeated in pass 2.

module BNFC.Check.Pass1 where

import BNFC.Prelude

import qualified Data.List.NonEmpty as List1
import qualified Data.Map           as Map
import Lens.Micro.TH (makeLenses)

import qualified BNFC.Abs as A
import BNFC.Abs (HasPosition(..))
import BNFC.CF
import BNFC.Types.Position

import BNFC.Check.Monad

-- | The state and result of pass1.
data Pass1 = Pass1
  { _stCategories :: Map ICat PCatKind
      -- ^ The categories defined by the grammar.
  , _stKeywords   :: Map Keyword (List1 Position)
      -- ^ The keywords used in the grammar.
  }
  deriving Show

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

makeLenses ''Pass1

-- | Entry point for pass 1.

checkLBNF :: A.Grammar -> Check (A.Grammar, Pass1)
checkLBNF grammar = runStateT (checkGrammar grammar) $ Pass1 mempty mempty

-- * Pass 1 checker
---------------------------------------------------------------------------

-- | The monad for pass 1, manipulates 'Pass1'.
type M = StateT Pass1 Check

-- | Check a whole grammar, swallowing errorneous definitions.

checkGrammar :: A.Grammar -> M A.Grammar
checkGrammar (A.Grammar p defs) = A.Grammar p . catMaybes <$> mapM checkDef defs

-- | Check a definition.  Swallow it if it produces a recoverable error.

checkDef :: A.Def -> M (Maybe A.Def)
checkDef def =
  case def of
    A.Rule       (Just p) _ cat rhs -> may (addKeywords rhs) =<< do
                                       addCat p (ruleKind $ ROrdinary Parseable) cat
    A.Internal   (Just p) _ cat rhs -> addCat p (ruleKind $ ROrdinary Internal ) cat  -- no keywords when 'internal'!
    A.Token      (Just p) x _       -> addCat p (KToken NoPositionToken) $ identifierToCat x
    A.PosToken   (Just p) x _       -> addCat p (KToken   PositionToken) $ identifierToCat x
    A.Separator  (Just p) _ cat s   -> may (addKeywords (p, s)) =<< addListCat p cat
    A.Terminator (Just p) _ cat s   -> may (addKeywords (p, s)) =<< addListCat p cat
    A.Delimiters (Just p) _ _ _ _ _ -> failure p DelimitersNotSupported
    A.Coercions  (Just p) x n       -> may (addKeywords [(p, "("), (p, ")")]) =<< addCoercions p x n
    A.Rules      (Just p) x rhs     -> may (addKeywords rhs) =<< do
                                       addCat p (ruleKind RRules) $ identifierToCat x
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

  -- Run a computation if definition wasn't dropped.
  may :: M () -> Maybe A.Def -> M (Maybe A.Def)
  may m = traverse (<$ m)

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
    storeCat kind = keep $ modifying stCategories $ Map.insert cat $ WithPosition p kind

  addCoercions p (A.Identifier (_, x)) n = do
    case parseCoerceCat x of
      Cat y       -> keep $ do
        forM [1..n] $ \ i ->
          addCat' (toPosition p) (ruleKind RCoercion) $ CoerceCat y i
      CoerceCat{} -> failure p CoercionsOfCoerceCat
      ListCat{}   -> undefined

  lookupCat :: ICat -> M (Maybe PCatKind)
  lookupCat cat = Map.lookup cat <$> use stCategories

-- * Collecting keywords
---------------------------------------------------------------------------

class AddKeywords a where
  addKeywords :: a -> M ()

instance ToPosition p => AddKeywords (p, String) where
  addKeywords (p, s) = forM_ (List1.nonEmpty s) $ \ s1 -> do
    modifying stKeywords $ Map.insertWith (<>) (Keyword s1) $ singleton $ toPosition p

instance AddKeywords a => AddKeywords [a] where
  addKeywords = mapM_ addKeywords

instance AddKeywords A.RHS where
  addKeywords (A.RHS _ rhs) = addKeywords rhs

instance AddKeywords A.Item where
  addKeywords = \case
    A.Terminal (Just p) s -> addKeywords (p, s)
    A.Terminal Nothing  s -> undefined
    A.NTerminal{}  -> return ()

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
