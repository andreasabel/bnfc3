-- | First pass of processing a LBNF file.
--
-- - Find all the categories defined in a LBNF grammar.
-- - Complain about duplicate categories.

{-# LANGUAGE NoImplicitPrelude #-}

module BNFC.Check.Pass1 where

import BNFC.Prelude
import qualified BNFC.Abs as A
-- import BNFC.CF

import BNFC.Check.Monad

-- grammarCategories :: A.Grammar -> Check (Categories, [A.Def])

type M = Check

checkGrammar :: A.Grammar -> M [A.Def]
checkGrammar (A.Grammar _ defs) = catMaybes <$> mapM checkDef defs

-- | Swallow errorneous definitions.
checkDef :: A.Def -> M (Maybe A.Def)
checkDef def =
  case def of
    A.Rule       p _ cat _        -> ret -- addCat p Parseable cat
    A.Internal   p _ cat _        -> ret -- addCat p Internal cat
    A.Token      p x _            -> ret -- addTokenCat p NoPosition x
    A.PosToken   p x _            -> ret -- addTokenCat p Position x
    A.Separator  p nonempty cat _ -> ret -- addListCat p nonempty cat
    A.Terminator p nonempty cat _ -> ret -- addListCat p nonempty cat
    A.Delimiters p _ _ _ _ _      -> skip $ atPosition p $ recoverableError DelimitersNotSupported
    A.Coercions  p x n            -> ret -- addCoercions p x n
    A.Rules      p x _            -> ret -- addCat p Parseable (identifierToCat x)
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
  ret = return $ Just def
  skip = (Nothing <$)
