{-# LANGUAGE OverloadedStrings #-}

-- | Source locations (positions).

module BNFC.Types.Position where

import BNFC.Prelude

-- | Decorating something with a 'Position'.

data WithPosition a = WithPosition
  { wpPos   :: !Position
  , wpThing :: a
  } deriving (Eq, Ord, Show, Functor, Foldable, Traversable)

-- | Possibly decorating something with a 'Position'.

data WithPosition' a = WithPosition'
  { wpPos'   :: !Position'
  , wpThing' :: a
  } deriving (Show, Functor, Foldable, Traversable)

-- | A 'Position' or none.

type Position' = Maybe Position

-- | A source location (line, column).

data Position = Position
  { posLine :: !Int  -- ^ Starting at line, counting from 1.  (0 for invalid line.)
  , posCol  :: !Int  -- ^ Starting at column, counting from 1.  (0 for invalid column.)
  }
  deriving (Eq, Ord, Show)

instance Bounded Position where
  minBound = Position 0 0
  maxBound = Position maxBound maxBound

-- | Something that can be parsed into a 'Position'.

class ToPosition p where
  toPosition :: p -> Position

instance ToPosition Position where
  toPosition = id

instance ToPosition (Int, Int) where
  toPosition = uncurry Position

-- | Something that can be parsed into a 'Position''.

class ToPosition' p where
  toPosition' :: p -> Position'

instance ToPosition' Position' where
  toPosition' = id

instance ToPosition' Position where
  toPosition' = Just

instance ToPosition' (Int, Int) where
  toPosition' = Just . uncurry Position

instance ToPosition' (Maybe (Int, Int)) where
  toPosition' = fmap (uncurry Position)

-- Decoration instances
---------------------------------------------------------------------------

instance Decoration WithPosition where
  traverseF  f (WithPosition pos x) = WithPosition pos <$> f x
  traverseF2 f (WithPosition pos x) = bimap (WithPosition pos) (WithPosition pos) $ f x

instance Decoration WithPosition' where
  traverseF  f (WithPosition' pos x) = WithPosition' pos <$> f x
  traverseF2 f (WithPosition' pos x) = bimap (WithPosition' pos) (WithPosition' pos) $ f x

-- Pretty instances
---------------------------------------------------------------------------

instance Pretty Position where
  pretty (Position l c) = hcat [ pretty l, ":", pretty c ]

-- instance {-# OVERLAPPING #-} Pretty Position' where
--   pretty = maybe mempty pretty

instance Pretty a => Pretty (WithPosition a) where
  pretty (WithPosition p a) = pretty p <> colon <+> pretty a

instance Pretty a => Pretty (WithPosition' a) where
  pretty (WithPosition' mp a) = maybe mempty (\ p -> pretty p <> colon) mp <+> pretty a
