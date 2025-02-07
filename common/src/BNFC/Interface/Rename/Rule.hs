module BNFC.Interface.Rename.Rule
  ( Rule (Renaming, Sequence, Alternative, Accept)
  , decide
  , renaming
  , renaming1
  , modifying
  , rejecting
  , modifyingAll
  , idRule
  ) where

import Data.Map qualified as Map

import BNFC.Interface.Rename.Decision (Decision (..))
import BNFC.Interface.Rename.Pattern (Pattern (Always), matches, optimizePattern)
import BNFC.Interface.Rename.Transform (Transform, transform)
import BNFC.Prelude hiding (modifying)
import BNFC.Utils.Tuple (traverseBoth)

decide :: Rule -> Text1 -> Decision
decide Accept _ = Unchanged
decide (Renaming map) text = case Map.lookup text map of
  Just t -> Changed t
  Nothing -> Unchanged
decide (Modifying pat trans) text =
  if matches pat text then Changed (transform trans text) else Unchanged
decide (Rejecting pat) text =
  if matches pat text then Rejected else Unchanged
decide (Sequence r1 r2) text = case decide r1 text of
  Unchanged -> decide r2 text
  Changed ct -> decide r2 ct
  Rejected -> Rejected
decide (Alternative r1 r2) text = case decide r1 text of
  Rejected -> decide r2 text
  d -> d

-- | A rename rule that either accepts, rejects, or changes the name of a
-- function, label, or category.
data Rule
  = -- | Contains mappings from strings to strings that should be renamed. If
    -- a string isn't in the map, the string is accepted
    Renaming (Map Text1 Text1)
  | -- | Modifies everything matching the pattern according to the given transformation
    Modifying Pattern Transform
  | -- | Rejects everything matching the given pattern
    Rejecting Pattern
  | -- | Performs the first rule, followed by the second rule. If any of those
    -- rejects the string, the string is rejected. If the first rule modifies the
    -- string, the modified string is passed to the second rule
    Sequence Rule Rule
  | -- | Performs the first rule, and if it rejects the string, performs the
    -- second rule
    Alternative Rule Rule
  | -- | Accept all input as-is
    Accept
  deriving (Eq, Show)

-- | A rule that maps a label, definition, or category name, to another name.
-- Takes a list like @Map.fromList@. Since all labels, definitions, and
-- categories are non-empty text, the given texts must also be non-empty,
-- otherwise @Nothing@ is returned.
renaming :: [(Text, Text)] -> Maybe Rule
renaming texts = renaming1 <$> mapM (traverseBoth fromText) texts

-- | A rule that maps a label, definition, or category name, to another name.
-- Takes a list like @Map.fromList@.
renaming1 :: [(Text1, Text1)] -> Rule
renaming1 = Renaming . Map.fromList

-- | Modifies all labels, definitions, and category names matching the given pattern, according
-- to the given transform.
modifying :: Pattern -> Transform -> Rule
modifying pat trans = Modifying (optimizePattern pat) trans

-- | Reject all labels, definitions, and category names matching the given pattern
rejecting :: Pattern -> Rule
rejecting = Rejecting . optimizePattern

-- | A rule that modifies all input according to the given transform
modifyingAll :: Transform -> Rule
modifyingAll = Modifying Always

idRule :: Rule
idRule = Accept
