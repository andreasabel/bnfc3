-- | Function combinators.
module BNFC.Utils.Function where

import Prelude

-- | @applyWhen b f a@ applies @f@ to @a@ when @b@.
applyWhen :: Bool -> (a -> a) -> a -> a
applyWhen b f = if b then f else id

-- | @applyUnless b f a@ applies @f@ to @a@ unless @b@.
applyUnless :: Bool -> (a -> a) -> a -> a
applyUnless b f = if b then id else f

-- | @Just x `orElse` y = x@, and @Nothing `orElse` y = y@.
orElse :: Maybe a -> a -> a
orElse Nothing = id
orElse (Just x) = const x
