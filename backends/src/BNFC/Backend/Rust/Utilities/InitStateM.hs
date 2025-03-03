{-# OPTIONS_GHC -Wno-type-equality-out-of-scope #-}

module BNFC.Backend.Rust.Utilities.InitStateM
  ( InitStateM
  , runInitStateM
  , liftInitStateM
  , setGenerics
  , setUsesAlloc
  , getUsesAlloc
  , setInteriorTypes
  , setEnumVariants
  , getEnumIdent
  ) where

import BNFC.Interface (BackendEnv, BackendExec)
import BNFC.Prelude
import Data.Map qualified as Map
import Data.Set qualified as Set

import BNFC.Backend.Rust.State (GenericParams, UsesAlloc)
import BNFC.Backend.Rust.Utilities.Abs (GenericParam, Ident)
import BNFC.Backend.Rust.Utilities.Constraint

-- | Lifts an 'InitStateM b a' into a 'BackendExec b a'
liftInitStateM :: forall a b. RustConstraint b => InitStateM b a -> BackendExec b a
-- liftInitStateM r = ask <&> (runState Map.emty) . runReaderT m
liftInitStateM r = (flip evalState emptyS) . runReaderT r <$> ask

-- | A 'Reader' monad that reads 'BackendEnv b'
-- type InitStateM b a = Reader (BackendEnv b) a
-- type S = Map Ident (Set GenericParam)
data S = S
  { absTypeGenerics :: GenericParams
  , absInteriorTypes :: AbsTypes
  , usesAlloc :: UsesAlloc
  , variantToENum :: Map Ident Ident
  }
  deriving Show

type AbsTypes = Map Ident (Set Ident)

emptyS :: S
emptyS = S Map.empty Map.empty Set.empty Map.empty

type InitStateM b a = ReaderT (BackendEnv b) (State S) a

-- runInitStateM :: RustConstraint b => InitStateM b a -> BackendEnv b -> (a, S)
-- runInitStateM r = flip runState emptyS . runReaderT r

runInitStateM
  :: RustConstraint b
  => InitStateM b a -> BackendEnv b -> (a, GenericParams, AbsTypes, UsesAlloc)
runInitStateM r env =
  let (a, S {absTypeGenerics, absInteriorTypes, usesAlloc}) = runState (runReaderT r env) emptyS
   in (a, absTypeGenerics, absInteriorTypes, usesAlloc)

setGenerics :: RustConstraint b => Set GenericParam -> Ident -> InitStateM b ()
setGenerics generics ident =
  modify . f =<< maybe generics (Set.union generics) <$> gets ((Map.lookup ident) . absTypeGenerics)
 where
  f g s@(S {absTypeGenerics = m}) = s {absTypeGenerics = Map.insert ident g m}

setUsesAlloc :: RustConstraint b => Ident -> InitStateM b ()
setUsesAlloc ident = modify f
 where
  f s@(S {usesAlloc = m}) = s {usesAlloc = Set.insert ident m}

getUsesAlloc :: RustConstraint b => Ident -> InitStateM b Bool
getUsesAlloc ident = gets usesAlloc <&> Set.member ident

-- getUsesAlloc' :: RustConstraint b => Ident -> BackendExec b Bool
-- getUsesAlloc' ident = Set.member ident <$> gets rustUsesAlloc

setInteriorTypes :: RustConstraint b => (Set Ident) -> Ident -> InitStateM b ()
setInteriorTypes idents ident =
  modify . f =<< maybe idents (Set.union idents) <$> gets ((Map.lookup ident) . absInteriorTypes)
 where
  f g s@(S {absInteriorTypes = m}) = s {absInteriorTypes = Map.insert ident g m}

getEnumIdent :: RustConstraint b => Ident -> InitStateM b (Maybe Ident)
getEnumIdent ident = Map.lookup ident <$> gets variantToENum

setEnumVariants :: RustConstraint b => Ident -> [Ident] -> InitStateM b ()
setEnumVariants enumIdent variantIdents = modify $ \s@(S {variantToENum = m}) -> s {variantToENum = foldl (\m' i -> Map.insert i enumIdent m') m variantIdents}

-- getGenerics :: RustConstraint b => Ident -> BackendExec b (Set GenericParam)
-- getGenerics ident = gets $ fromMaybe Set.empty . Map.lookup ident . rustGenerics

-- setGenerics' :: RustConstraint b => Set GenericParam -> Ident -> BackendExec b ()
-- -- setGenerics' generics ident = modify . (f . (Map.insert ident)) =<< maybe generics (Set.union generics) <$> gets (Map.lookup ident) . rustGenerics
-- setGenerics' generics ident = do
--   m <- gets rustGenerics
--   let gs = maybe generics (Set.union generics) . Map.lookup ident $ m
--   let newm = Map.insert ident gs m
--   let f s = s {rustGenerics = newm}
--   modify $ f
