-- | List utilities
module BNFC.Utils.List where

import Prelude (Bool)

-- | Alternate elements of first and second lists until one is empty.
-- The resulting list has twice the length of the shorter list.
--
-- Specification: @interleave = concat . map (\ (x, y) -> [x, y]) . zip@.
interleave :: [a] -> [a] -> [a]
interleave (a : as) (b : bs) = a : b : interleave as bs
interleave _ _ = []

consIf :: Bool -> a -> [a] -> [a]
consIf b x xs = if b then x : xs else xs
{-# INLINE consIf #-}
