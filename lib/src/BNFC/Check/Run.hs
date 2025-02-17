{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Entrypoint for the LBNF checker.
module BNFC.Check.Run where

import BNFC.Abs qualified as A
import BNFC.CF
import BNFC.Check.Backend qualified as BackendPass
import BNFC.Check.Messages
import BNFC.Check.Monad
import BNFC.Check.Pass1 qualified as Pass1
import BNFC.Check.Pass2 qualified as Pass2
import BNFC.Interface
import BNFC.Prelude

checkGrammar
  :: forall b
   . Backend b
  => CompileOptions
  -> BackendOptions b
  -> A.Grammar
  -> (CheckMessages, Either PInstantError (LBNF, BackendState b))
checkGrammar compileOpts backendOpts grammar =
  runCheck
    $ Pass1.checkLBNF grammar
    >>= uncurry Pass2.checkLBNF
    >>= BackendPass.checkLBNF @b compileOpts backendOpts

checkGrammarNoBackend :: A.Grammar -> (CheckMessages, Either PInstantError LBNF)
checkGrammarNoBackend grammar = runCheck $ do
  uncurry Pass2.checkLBNF =<< Pass1.checkLBNF grammar
