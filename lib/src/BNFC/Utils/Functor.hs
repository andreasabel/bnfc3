module BNFC.Utils.Functor where

import Prelude (Functor, fmap, (.))

(<$$>) :: (Functor f, Functor g) => (a -> b) -> f (g a) -> f (g b)
(<$$>) = fmap . fmap
{-# INLINE (<$$>) #-}
infixl 4 <$$>

ffmap :: (Functor f, Functor g) => (a -> b) -> f (g a) -> f (g b)
ffmap = (<$$>)
{-# INLINE ffmap #-}
