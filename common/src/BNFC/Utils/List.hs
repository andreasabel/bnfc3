-- | List utilities
module BNFC.Utils.List where

-- | Alternate elements of first and second lists until one is empty.
-- The resulting list has twice the length of the shorter list.
--
-- Specification: @interleave = concat . map (\ (x, y) -> [x, y]) . zip@.
interleave :: [a] -> [a] -> [a]
interleave (a : as) (b : bs) = a : b : interleave as bs
interleave _ _ = []
