module BNFC.Utils.Functor where

import Prelude (Functor, flip, fmap, (.))

(<&&>) :: (Functor f, Functor g) => f (g a) -> (a -> b) -> f (g b)
(<&&>) = flip ffmap
{-# INLINE (<&&>) #-}
infixl 1 <&&>

(<$$>) :: (Functor f, Functor g) => (a -> b) -> f (g a) -> f (g b)
(<$$>) = fmap . fmap
{-# INLINE (<$$>) #-}
infixl 4 <$$>

ffmap :: (Functor f, Functor g) => (a -> b) -> f (g a) -> f (g b)
ffmap = (<$$>)
{-# INLINE ffmap #-}
