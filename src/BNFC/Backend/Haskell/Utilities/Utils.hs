module BNFC.Backend.Haskell.Utilities.Utils where

import BNFC.CF

import BNFC.Prelude

import BNFC.Types.Position

import           Data.List   (intersperse, sortBy)
import qualified Data.Map as Map


-- | Generalization of 'Control.Monad.unless'.

unless :: Monoid m => Bool -> m -> m
unless False m = m
unless True  _ = mempty

-- | Generalization of 'Control.Monad.when'.

when :: Monoid m => Bool -> m -> m
when True  m = m
when False _ = mempty
