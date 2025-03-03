module BNFC.Backend.Rust.InitState where

import BNFC.Interface
import BNFC.Prelude
import Data.Map qualified as Map
import Data.Set qualified as Set

import BNFC.Backend.Rust.State
import BNFC.Backend.Rust.Utilities.Abs
import BNFC.Backend.Rust.Utilities.Constraint
import BNFC.Backend.Rust.Utilities.Convert
import BNFC.Backend.Rust.Utilities.InitStateM

rustInitState :: forall b. RustConstraint b => BackendEnv b -> Except String (BackendState b)
rustInitState env =
  return
    . mkRustBackendState abs usesAlloc
    $ fix generics
 where
  (abs, generics, identsMap, usesAlloc) = runInitStateM (genRustAbs @b) env
  fix :: GenericParams -> GenericParams
  fix genericsMap = let gm = computeTypeDependencies genericsMap in if genericsMap == gm then gm else fix gm
  computeTypeDependencies
    :: GenericParams -> GenericParams
  computeTypeDependencies genericsMap =
    Map.fromList $ fmap extendGenericsFromDependent $ Map.toList genericsMap
   where
    extendGenericsFromDependent :: (Ident, Set GenericParam) -> (Ident, Set GenericParam)
    extendGenericsFromDependent (ident, gs) = case Map.lookup ident identsMap of
      Just idents ->
        ( ident
        , Set.union gs . Set.unions . mapMaybe (flip Map.lookup genericsMap) $ Set.toList idents
        )
      Nothing -> (ident, gs)
