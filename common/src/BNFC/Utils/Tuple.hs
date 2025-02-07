module BNFC.Utils.Tuple where

import BNFC.Prelude

traverseBoth :: Applicative f => (a -> f b) -> (a, a) -> f (b, b)
traverseBoth f (a, b) = (,) <$> f a <*> f b

both :: (a -> b) -> (a, a) -> (b, b)
both f (a, b) = (f a, f b)

dup :: a -> (a, a)
dup a = (a, a)
