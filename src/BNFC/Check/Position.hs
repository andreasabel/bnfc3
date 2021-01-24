
module BNFC.Check.Position where

import BNFC.Prelude

data WithPosition a = WithPosition
  { wpPos   :: Position'
  , wpThing :: a
  } deriving (Show, Functor, Foldable, Traversable)

type Position' = Maybe Position
data Position = Position
  { posLine :: Int  -- ^ Starting at line.
  , posCol  :: Int  -- ^ Starting at column.
  }
  deriving (Eq, Ord, Show)

class ToPosition p where
  toPosition :: p -> Position'

instance ToPosition Position' where
  toPosition = id

instance ToPosition Position where
  toPosition = Just

instance ToPosition (Int, Int) where
  toPosition = Just . uncurry Position

instance ToPosition (Maybe (Int, Int)) where
  toPosition = fmap (uncurry Position)


distPositionEither :: WithPosition (Either a b) -> Either (WithPosition a) (WithPosition b)
distPositionEither (WithPosition p e) = bimap (WithPosition p) (WithPosition p) e
