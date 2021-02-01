{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE TemplateHaskell #-}

-- | Second pass of processing a LBNF file.
--

module BNFC.Check.Pass2 where

import BNFC.Prelude
import Lens.Micro.TH (makeLenses)
import qualified Data.Map as Map

import qualified BNFC.Abs as A
import BNFC.Abs (HasPosition(..))
import BNFC.CF
import BNFC.Types.Position
import BNFC.Types.Regex

import BNFC.Check.Monad
import BNFC.Check.Pass1
  ( Pass1(..), DefinedICats, stDefinedCats, stKeywords
  , parseCat, parseICat
  )
import BNFC.Check.Regex

-- | Entry point for pass 2.

checkLBNF :: A.Grammar -> Pass1 -> Check LBNF
checkLBNF grammar (Pass1{..}) = checkGrammar grammar `runReaderT` _stDefinedCats `execStateT` st
  where
  st = initLBNF
    { _lbnfKeywords = _stKeywords
    }
  -- Note: we could add list categories which are used but not defined
  -- with their standard definition @terminator Cat ""@.
  -- See issue: BNFC/bnfc#336.
  -- These should be added before pass2 runs.

type M = ReaderT DefinedICats (StateT LBNF Check)


checkGrammar :: A.Grammar -> M ()
checkGrammar (A.Grammar _ defs) = mapM_ checkDef defs

checkDef :: A.Def -> M ()
checkDef def =
  case def of
    A.Rule       (Just p) _ cat _        -> todo
    A.Internal   (Just p) _ cat _        -> todo
    A.Token      (Just p) x re           -> addTokenDef (toPosition p) x NoPositionToken re
    A.PosToken   (Just p) x re           -> addTokenDef (toPosition p) x   PositionToken re
    A.Separator  (Just p) nonempty cat _ -> todo
    A.Terminator (Just p) nonempty cat _ -> todo
    A.Delimiters (Just p) _ _ _ _ _      -> panic $ "Delimiters should have"
                                                 ++ "been filtered in Pass1" -- filtered in pass 1
    A.Coercions  (Just p) x n            -> todo -- addCoercions p x n
    A.Rules      (Just p) x _            -> todo

    A.Entryp     (Just p) cats           -> mapM_ (addEntryPoint <=< checkCat) cats
      where
      addEntryPoint (WithPosition p c) = modifying lbnfEntryPoints $ Map.insertWith (<>) c $ singleton p

    A.Function{}   -> todo

    -- Lexer stuff:
    A.Comment  (Just p) s     -> modifying lbnfLineComments  $ Map.insert (toPosition p) $ LineComment s
    A.Comments (Just p) s1 s2 -> modifying lbnfBlockComments $ Map.insert (toPosition p) $ BlockComment s1 s2
      -- NB: Map.insert is safe (not to overwrite) because we cannot have two
      -- definitions with the same position

    A.Layout     (Just p) ss -> mapM_ (addLayoutKeyword lbnfLayoutStart lbnfLayoutStop $ toPosition p) ss
    A.LayoutStop (Just p) ss -> mapM_ (addLayoutKeyword lbnfLayoutStop lbnfLayoutStart $ toPosition p) ss
    A.LayoutTop  (Just p)    -> use lbnfLayoutTop >>= \case
      Nothing  -> assign lbnfLayoutTop $ Just $ toPosition p
      Just old -> atPosition p $ warn $ DuplicateLayoutTop old

    _ -> panic "position cannot be Nothing"

  where
  todo = return ()

-- | Check that a category is defined and convert it into internal representation
checkCat :: A.Cat -> M (WithPosition Cat)
checkCat c = atPosition p $ WithPosition p <$> do
  mapReaderT lift $ parseICat $ parseCat c
  where
  p = maybe (panic "position cannot be Nothing") toPosition $ hasPosition c

-- | Add a token category (position carrying or not) defined by a regular expression.

addTokenDef :: Position -> A.Identifier -> PositionToken -> A.Reg -> M ()
addTokenDef pos (A.Identifier (xp, x)) posTok reg = atPosition pos $ do
  modifying lbnfTokenDefs $ Map.insert x $ WithPosition pos def
  unless (satisfiable regex) $ warn             $ EmptyToken    x regex
  when   (nullable    regex) $ recoverableError $ NullableToken x regex
  where
  regex = normRegex reg
  def = TokenDef
    { positionToken = posTok
    , regexToken    = regex
    }

-- | Add a keyword that starts or stops layout.

addLayoutKeyword
  :: Lens' LBNF LayoutKeywords   -- ^ add here
  -> Lens' LBNF LayoutKeywords   -- ^ shouldn't be in here
  -> Position
  -> String                      -- ^ shouldn't be empty
  -> M ()
addLayoutKeyword _  _      p []    = atPosition p $ warn EmptyLayoutKeyword
addLayoutKeyword we others p (c:s) = atPosition p $ do
  -- Check that keyword isn't amoung the @others@.
  -- If it is there, ignore it with a recoverable error.
  (Map.lookup kw <$> use others) >>= \case
    Just pold -> recoverableError $ ConflictingUsesOfLayoutKeyword kw pold
    Nothing -> do
      -- Check that keyword is defined in the grammar, otherwise ignore.
      (Map.lookup kw <$> use lbnfKeywords) >>= \case
        Nothing -> warn $ UndefinedLayoutKeyword kw
        Just{}  -> do
        -- Check that keyword isn't defined as layout yet.
          (Map.lookup kw <$> use we) >>= \case
            Just pold -> warn $ DuplicateLayoutKeyword kw pold
            Nothing -> do
              -- Store layout keyword
              modifying we $ Map.insert kw p
  where
  kw = Keyword $ c :| s
