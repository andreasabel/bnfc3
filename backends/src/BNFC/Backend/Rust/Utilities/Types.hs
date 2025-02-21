{-# OPTIONS_GHC -Wno-type-equality-out-of-scope #-}

module BNFC.Backend.Rust.Utilities.Types where

import BNFC.Interface
import BNFC.Prelude

import BNFC.Backend.Rust.Options
import BNFC.Backend.Rust.State

type RustConstraint b =
  (Backend b, RustBackendOptions ~ BackendOptions b, RustBackendState ~ BackendState b)

-- | Lifts an 'EnvReader b a' into a 'BackendExec b a'
liftEnvReader :: forall a b. RustConstraint b => EnvReader b a -> BackendExec b a
liftEnvReader m = ask <&> runReader m

-- | A 'Reader' monad that reads 'BackendEnv b'
type EnvReader b a = Reader (BackendEnv b) a
