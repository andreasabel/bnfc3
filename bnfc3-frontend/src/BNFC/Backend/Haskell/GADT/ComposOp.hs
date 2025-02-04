{-# LANGUAGE OverloadedStrings #-}

module BNFC.Backend.Haskell.GADT.ComposOp where

import BNFC.Backend.Common.Utils

import BNFC.Prelude

composOp :: ModuleName -> String
composOp composOpModuleName = docToString defaultLayoutOptions $ composOpDoc composOpModuleName

composOpDoc :: ModuleName -> Doc ()
composOpDoc composOpModuleName =
  vsep
    [ "{-# LANGUAGE NoImplicitPrelude #-}"
    , "{-# LANGUAGE PolyKinds #-}"
    , "{-# LANGUAGE Rank2Types #-}"
    , emptyDoc
    , "module" <+> fromString composOpModuleName
    , "  ( Compos(compos)"
    , "  , composOp"
    , "  , composOpM"
    , "  , composOpM_"
    , "  , composOpMonoid"
    , "  , composOpMPlus"
    , "  , composOpFold"
    , "  ) where"
    , emptyDoc
    , "import Control.Applicative    ( Applicative, pure, (<*>), (*>) )"
    , "import Control.Monad          ( MonadPlus, mzero, mplus )"
    , emptyDoc
    , "import Data.Function          ( (.) )"
    , "import Data.Functor.Identity  ( Identity(Identity), runIdentity )"
    , "import Data.Monoid            ( Monoid, mempty, mappend )"
    , emptyDoc
    , "class Compos t where"
    , "  compos :: (forall a. a -> m a) -> (forall a b. m (a -> b) -> m a -> m b)"
    , "         -> (forall a. t a -> m (t a)) -> t c -> m (t c)"
    , emptyDoc
    , "composOp :: Compos t => (forall a. t a -> t a) -> t c -> t c"
    , "composOp f = runIdentity . composOpM (Identity . f)"
    , emptyDoc
    , "composOpM :: (Compos t, Applicative m) => (forall a. t a -> m (t a)) -> t c -> m (t c)"
    , "composOpM = compos pure (<*>)"
    , emptyDoc
    , "composOpM_ :: (Compos t, Applicative m) => (forall a. t a -> m ()) -> t c -> m ()"
    , "composOpM_ = composOpFold (pure ()) (*>)"
    , emptyDoc
    , "composOpMonoid :: (Compos t, Monoid m) => (forall a. t a -> m) -> t c -> m"
    , "composOpMonoid = composOpFold mempty mappend"
    , emptyDoc
    , "composOpMPlus :: (Compos t, MonadPlus m) => (forall a. t a -> m b) -> t c -> m b"
    , "composOpMPlus = composOpFold mzero mplus"
    , emptyDoc
    , "composOpFold :: Compos t => b -> (b -> b -> b) -> (forall a. t a -> b) -> t c -> b"
    , "composOpFold z c f = unC . compos (\\_ -> C z) (\\(C x) (C y) -> C (c x y)) (C . f)"
    , emptyDoc
    , "newtype C b a = C { unC :: b }"
    ]
