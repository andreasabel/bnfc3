{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Entrypoint for the LBNF checker.
module BNFC.Check.Run where

import BNFC.Abs qualified as A
import BNFC.Backend.CommonInterface.Backend (Backend, BackendOptions, BackendState)
import BNFC.CF
import BNFC.Check.Monad
import BNFC.Check.Pass1 qualified as Pass1
import BNFC.Check.Pass2 qualified as Pass2
import BNFC.Options.GlobalOptions
import BNFC.Prelude

checkGrammar :: A.Grammar -> (Warnings, RecoverableErrors, Either PFatalError LBNF)
checkGrammar grammar = runCheck $ do
  uncurry Pass2.checkLBNF =<< Pass1.checkLBNF grammar

checkGrammarBackend
  :: forall b
   . Backend b
  => GlobalOptions
  -> BackendOptions b
  -> A.Grammar
  -> (Warnings, RecoverableErrors, Either PFatalError LBNF, BackendState b)
checkGrammarBackend = undefined
