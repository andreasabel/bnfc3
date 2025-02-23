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

checkGrammarRaw
  :: forall b
   . Backend b
  => CompileOptions
  -> BackendOptions b
  -> A.Grammar
  -> (CheckMessages, Either PInstantError (LBNF, BackendState b))
checkGrammarRaw compileOpts backendOpts grammar =
  runCheck
    $ Pass1.checkLBNF grammar
    >>= uncurry Pass2.checkLBNF
    >>= BackendPass.checkLBNF @b compileOpts backendOpts

checkGrammar
  :: forall b
   . Backend b
  => CompileOptions
  -> BackendOptions b
  -> A.Grammar
  -> CheckResult (LBNF, BackendState b)
checkGrammar compileOpts backendOpts grammar = uncurry finalize $ checkGrammarRaw @b compileOpts backendOpts grammar

checkGrammarNoBackendRaw :: A.Grammar -> (CheckMessages, Either PInstantError LBNF)
checkGrammarNoBackendRaw grammar = runCheck $ do
  uncurry Pass2.checkLBNF =<< Pass1.checkLBNF grammar

checkGrammarNoBackend :: A.Grammar -> CheckResult LBNF
checkGrammarNoBackend grammar = uncurry finalize $ checkGrammarNoBackendRaw grammar

data CheckResult a
  = CheckSuccess ([PInformative], [PWarning]) a
  | CheckFailure CheckMessages (Maybe PInstantError)
  deriving Show

getCheckInformative :: CheckResult a -> [PInformative]
getCheckInformative (CheckSuccess (i, _) _) = i
getCheckInformative (CheckFailure msgs _) = checkInformative msgs

getCheckWarnings :: CheckResult a -> [PWarning]
getCheckWarnings (CheckSuccess (_, warns) _) = warns
getCheckWarnings (CheckFailure msgs _) = checkWarnings msgs

finalize :: CheckMessages -> Either PInstantError res -> CheckResult res
finalize msgs' result =
  ( case (result, errs) of
      (Left e, _) -> CheckFailure msgs (Just e)
      (Right r, []) -> CheckSuccess (infos, warns) r
      (res, _) -> CheckFailure msgs (leftToMaybe res)
  )
 where
  infos = reverse (checkInformative msgs')
  warns = reverse (checkWarnings msgs')
  errs = reverse (checkDeferredErrors msgs')
  msgs =
    CheckMessages
      { checkInformative = infos
      , checkWarnings = warns
      , checkDeferredErrors = errs
      }
