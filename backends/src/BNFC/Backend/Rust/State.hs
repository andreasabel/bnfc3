module BNFC.Backend.Rust.State where

import BNFC.CF (Symbol)
import BNFC.Interface
import BNFC.Prelude
import Data.Map qualified as Map
import Data.Set qualified as Set

import BNFC.Backend.Rust.Utilities.Abs
import BNFC.Backend.Rust.Utilities.Mod

data RustBackendState = RustSt
  { rustSymbols :: Map Symbol Text1
  , rustMods :: Set Mod
  , rustAbs :: RustAbs
  , rustUsesAlloc :: UsesAlloc
  , rustGenerics :: GenericParams
  }

type GenericParams = Map Ident (Set GenericParam)
type UsesAlloc = Set Ident

mkRustBackendState :: RustAbs -> UsesAlloc -> GenericParams -> RustBackendState
mkRustBackendState = RustSt Map.empty Set.empty

getUsesAlloc :: (Backend b, RustBackendState ~ BackendState b) => Ident -> BackendExec b Bool
getUsesAlloc ident = Set.member ident <$> gets rustUsesAlloc

getGenerics
  :: (Backend b, RustBackendState ~ BackendState b) => Ident -> BackendExec b (Set GenericParam)
getGenerics ident = gets $ fromMaybe Set.empty . Map.lookup ident . rustGenerics

allGenerics :: (Backend b, RustBackendState ~ BackendState b) => BackendExec b (Set GenericParam)
allGenerics = Set.unions . Map.elems <$> gets rustGenerics

allTypeParams :: (Backend b, RustBackendState ~ BackendState b) => BackendExec b (Set GenericParam)
allTypeParams = Set.filter isTypeParam . Set.unions . Map.elems <$> gets rustGenerics
