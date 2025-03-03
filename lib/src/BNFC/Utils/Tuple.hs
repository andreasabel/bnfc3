module BNFC.Utils.Tuple where

import Control.Applicative (Applicative (..))
import Data.Functor

traverseBoth :: Applicative f => (a -> f b) -> (a, a) -> f (b, b)
traverseBoth f (a, b) = (,) <$> f a <*> f b
{-# INLINE traverseBoth #-}

-- | Applies a unary function to the first element of a pair.
mapFst :: (a -> c) -> (a, b) -> (c, b)
mapFst f (a, b) = (f a, b)
{-# INLINE mapFst #-}

-- | Applies a unary function to the seoncd element of a pair. The same as 'Data.Functor.fmap'.
mapSnd :: (b -> c) -> (a, b) -> (a, c)
mapSnd = fmap
{-# INLINE mapSnd #-}

-- | Applies a unary function to both element of a pair.
both :: (a -> b) -> (a, a) -> (b, b)
both f (a, b) = (f a, f b)
{-# INLINE both #-}

-- | Duplicate the argument value.
dupe :: a -> (a, a)
dupe a = (a, a)
{-# INLINE dupe #-}

-- | Extract the first element of a 3-tuple.
fst3 :: (a, b, c) -> a
fst3 (a, _, _) = a
{-# INLINE fst3 #-}

-- | Extract the second element of a 3-tuple.
snd3 :: (a, b, c) -> b
snd3 (_, b, _) = b
{-# INLINE snd3 #-}

-- | Extract the third element of a 3-tuple.
trd3 :: (a, b, c) -> c
trd3 (_, _, c) = c
{-# INLINE trd3 #-}

-- | Extract the first element of a 4-tuple.
fst4 :: (a, b, c, d) -> a
fst4 (a, _, _, _) = a
{-# INLINE fst4 #-}

-- | Extract the second element of a 4-tuple.
snd4 :: (a, b, c, d) -> b
snd4 (_, b, _, _) = b
{-# INLINE snd4 #-}

-- | Extract the third element of a 4-tuple.
trd4 :: (a, b, c, d) -> c
trd4 (_, _, c, _) = c
{-# INLINE trd4 #-}

-- | Extract the fourth element of a 4-tuple.
fth4 :: (a, b, c, d) -> d
fth4 (_, _, _, d) = d
{-# INLINE fth4 #-}
