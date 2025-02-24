module BNFC.Backend.Rust.InitState where

import BNFC.Interface
import BNFC.Prelude
import Data.Map qualified as Map
import Data.Set qualified as Set

import BNFC.Backend.Rust.State
import BNFC.Backend.Rust.Utilities.Convert
import BNFC.Backend.Rust.Utilities.Types

rustInitState :: forall b. RustConstraint b => BackendEnv b -> Except String (BackendState b)
rustInitState = return . RustSt Map.empty Set.empty . runReader (genRustAbs @b)
