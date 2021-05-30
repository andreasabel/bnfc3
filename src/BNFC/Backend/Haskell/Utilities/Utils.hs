module BNFC.Backend.Haskell.Utilities.Utils where

import BNFC.CF

import BNFC.Prelude

import BNFC.Types.Position

import qualified Data.Map     as Map
import           Data.List   (intersperse, sortBy)

import qualified Data.Map as Map

-- | sort functions (define pragma) according to their
-- definition order in the .cf file.

sortFunctions :: Functions -> [(LabelName,Function)]
sortFunctions funs = sorted
  where
    withPos :: [(Position, (LabelName, WithPosition Function))]
    withPos = zip ( (wpPos . snd) <$> (Map.toList funs)) (Map.toList funs)
    sorted :: [(LabelName, Function)]
    sorted = (removePosition . snd) <$> sortBy (\(p1,_) (p2,_) -> compare p1 p2) withPos
    removePosition :: (LabelName, WithPosition Function)
                      -> (LabelName, Function)
    removePosition (c,pt) = (c, wpThing pt)

-- | sort tokens (token pragma) according to their
-- definition order in the .cf file.

sortTokens :: TokenDefs -> [(CatName,TokenDef)]
sortTokens defs = sorted
  where
    withPos :: [(Position, (CatName, WithPosition TokenDef))]
    withPos = zip ( (wpPos . snd) <$> (Map.toList defs)) (Map.toList defs)
    sorted :: [(CatName, TokenDef)]
    sorted = (removePosition . snd) <$> sortBy (\(p1,_) (p2,_) -> compare p1 p2) withPos
    removePosition :: (CatName, WithPosition TokenDef) -> (CatName, TokenDef)
    removePosition (c,pt) = (c, wpThing pt)
