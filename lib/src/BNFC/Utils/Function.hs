-- | Function combinators.
module BNFC.Utils.Function where

import Prelude

-- | @applyWhen b f a@ applies @f@ to @a@ when @b@.
applyWhen :: Bool -> (a -> a) -> a -> a
applyWhen b f = if b then f else id
{-# INLINE applyWhen #-}

-- | @applyUnless b f a@ applies @f@ to @a@ unless @b@.
applyUnless :: Bool -> (a -> a) -> a -> a
applyUnless b f = if b then id else f
{-# INLINE applyUnless #-}

-- | @Just x `orElse` y = x@, and @Nothing `orElse` y = y@.
orElse :: Maybe a -> a -> a
orElse Nothing = id
orElse (Just x) = const x

toMaybe :: Bool -> a -> Maybe a
toMaybe True a = Just a
toMaybe False _ = Nothing

leftToMaybe :: Either a b -> Maybe a
leftToMaybe (Left a) = Just a
leftToMaybe _ = Nothing

-- | Blackbird (B1) combinator. Function composition in which
--   the second function is of arity 2.
comp2 :: (c -> d) -> (a -> b -> c) -> a -> b -> d
comp2 g f a b = g (f a b)
{-# INLINE comp2 #-}

-- | Bunting (B2) combinator. Function composition in which
--   the second function is of arity 3.
comp3 :: (d -> e) -> (a -> b -> c -> d) -> a -> b -> c -> e
comp3 g f a b c = g (f a b c)
{-# INLINE comp3 #-}

-- | Becard (B3) combinator. Function composition in which
--   the second function is of arity 4.
comp4 :: (e -> f) -> (a -> b -> c -> d -> e) -> a -> b -> c -> d -> f
comp4 g f a b c d = g (f a b c d)
{-# INLINE comp4 #-}

-- | Flip arguments of a function with arity 3.
flip3 :: (a -> b -> c -> d) -> c -> b -> a -> d
flip3 f c b a = f a b c
{-# INLINE flip3 #-}

-- | Flip arguments of a function with arity 4.
flip4 :: (a -> b -> c -> d -> e) -> d -> c -> b -> a -> e
flip4 f d c b a = f a b c d
{-# INLINE flip4 #-}

-- | Map the first argument to the ternary function @f@
--   with the unary function @g@. Ternary equivalent of
--   'Control.Arrow.first' for @(->)@.
first3 :: (e -> a) -> (a -> b -> c -> d) -> e -> b -> c -> d
first3 g f e = f (g e)
{-# INLINE first3 #-}

-- | Map the second argument to the ternary function @f@
--   with the unary function @g@. Ternary equivalent of
--   'Control.Arrow.second' for @(->)@.
second3 :: (e -> b) -> (a -> b -> c -> d) -> a -> e -> c -> d
second3 g f a e = f a (g e)
{-# INLINE second3 #-}

-- | Map the third argument to the ternary function @f@
--   with the unary function @g@.
third3 :: (e -> c) -> (a -> b -> c -> d) -> a -> b -> e -> d
third3 g f a b e = f a b (g e)
{-# INLINE third3 #-}

-- | Reverse function composition. Equivalent to @'flip' (.)@.
(>.>) :: (a -> b) -> (b -> c) -> a -> c
(>.>) f g a = g (f a)
{-# INLINE (>.>) #-}

infixr 1 >.>

-- | Converts an uncurried (ternary) function to a curried function
curry3 :: ((a, b, c) -> d) -> a -> b -> c -> d
curry3 f a b c = f (a, b, c)
{-# INLINE curry3 #-}

-- | Converts an uncurried (quaternary) function to a curried function
curry4 :: ((a, b, c, d) -> e) -> a -> b -> c -> d -> e
curry4 f a b c d = f (a, b, c, d)
{-# INLINE curry4 #-}

-- | Converts a curried (ternary) function to an uncurried function
uncurry3 :: (a -> b -> c -> d) -> (a, b, c) -> d
uncurry3 f (a, b, c) = f a b c
{-# INLINE uncurry3 #-}

-- | Converts a curried (quaternary) function to an uncurried function
uncurry4 :: (a -> b -> c -> d -> e) -> (a, b, c, d) -> e
uncurry4 f (a, b, c, d) = f a b c d
{-# INLINE uncurry4 #-}

-- | Optionally combines a value @a@ with a @'Maybe' b@ by applying
--   a binary function @f :: a -> b -> c@. The return type is @'Either' a b@;
--   the @'Left'@ variant is returned when the @'Maybe'@ is @'Nothing'@, and
--   otherwise @'Right'@, containing the result of the application of @f@.
maybeCombine :: (a -> b -> c) -> a -> Maybe b -> Either a c
maybeCombine f a = \case
  Just b -> Right $ f a b
  Nothing -> Left a

partitionWith :: forall a b c. (a -> Either b c) -> [a] -> ([b], [c])
partitionWith f = go [] []
 where
  go :: [b] -> [c] -> [a] -> ([b], [c])
  go bs cs [] = (bs, cs)
  go bs cs (a : as) = case f a of
    Left b -> go (b : bs) cs as
    Right c -> go bs (c : cs) as
