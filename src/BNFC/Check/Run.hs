-- | Entrypoint for the LBNF checker.

{-# LANGUAGE NoImplicitPrelude #-}

module BNFC.Check.Run where

import BNFC.Prelude

import qualified BNFC.Abs as A

import BNFC.Check.Monad
import qualified BNFC.Check.Pass1 as Pass1

checkGrammar :: A.Grammar -> (Warnings, RecoverableErrors, Either PFatalError ())
checkGrammar grammar = runCheck $ () <$ Pass1.grammarCategories grammar
