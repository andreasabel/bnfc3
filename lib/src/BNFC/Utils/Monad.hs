module BNFC.Utils.Monad ((>>=/), forMM_) where

import Control.Monad
import Data.Foldable

-- | Sequentially compose two actions, passing any value produced by the
-- first as an argument to the second, and discard the value obtained
-- from the second in favour of the first.
--
-- Thus, @m '>>=/' k@ is equivalent to @m 'Control.Monad.>>=' k Control.Monad.'>>' m@.
(>>=/) :: Monad m => m a -> (a -> m b) -> m a
(>>=/) m k = m >>= k >> m
{-# INLINE (>>=/) #-}

infixl 1 >>=/

forMM_ :: (Foldable t, Monad m) => m (t a) -> (a -> m ()) -> m ()
forMM_ m f = mapM_ f =<< m
