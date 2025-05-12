module BNFC.Interface.Rename.Rule
  ( Rule (Renaming, Sequence, Alternative, Accept)
  , decide
  , renaming
  , renaming1
  , modifying
  , rejecting
  , modifyingAll
  , idRule
  , applyRule
  , applyRule'
  ) where

import Data.Map qualified as Map

import BNFC.Interface.Rename.Decision (Decision (..))
import BNFC.Interface.Rename.Pattern (Pattern (..), matches, optimizePattern)
import BNFC.Interface.Rename.Transform (Transform (..), transform)
import BNFC.Prelude hiding (modifying)

applyRule' :: Rule -> String1 -> Maybe String1
applyRule' r s1 = applyRule r (fromString1 s1) <&> toString1

applyRule :: Rule -> Text1 -> Maybe Text1
applyRule rule t1 = case decide rule t1 of
  Unchanged -> Just t1
  Changed new -> Just new
  Rejected -> Nothing

decide :: Rule -> Text1 -> Decision
decide rule text = case decide' rule text of
  c@(Changed new) -> if new == text then Unchanged else c
  r -> r

decide' :: Rule -> Text1 -> Decision
decide' Accept _ = Unchanged
decide' (Renaming m) text = maybe Unchanged Changed $ Map.lookup text m
decide' (Modifying pat trans) text =
  if matches pat text then Changed (transform trans text) else Unchanged
decide' (Rejecting pat) text =
  if matches pat text then Rejected else Unchanged
decide' (Sequence r1 r2) text = case decide r1 text of
  Unchanged -> decide' r2 text
  Changed ct -> case decide' r2 ct of
    Unchanged -> Changed ct
    x -> x
  Rejected -> Rejected
decide' (Alternative r1 r2) text = case decide r1 text of
  Rejected -> decide' r2 text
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

optimizeRule :: Rule -> Rule
optimizeRule (Modifying _ Nop) = Accept
optimizeRule r = r

-- | Modifies all labels, definitions, and category names matching the given pattern, according
-- to the given transform.
modifying :: Pattern -> Transform -> Rule
modifying pat = optimizeRule . Modifying (optimizePattern pat)

-- | Reject all labels, definitions, and category names matching the given pattern
rejecting :: Pattern -> Rule
rejecting = Rejecting . optimizePattern

-- | A rule that modifies all input according to the given transform
modifyingAll :: Transform -> Rule
modifyingAll = optimizeRule . Modifying Always

idRule :: Rule
idRule = Accept

instance Pretty Rule where
  pretty = prt 0
   where
    prt :: forall ann. Int -> Rule -> Doc ann
    prt _ (Renaming m) = "Renaming: " <+> vcat (map (\(k, v) -> nest 2 (pretty k <+> "to" <+> pretty v)) (Map.toList m))
    prt _ (Modifying p t) = "Modifying" <+> pretty p <+> "by" <+> pretty t
    prt _ (Rejecting p) = "Rejecting" <+> pretty p
    prt _ s@(Sequence _ _) = "Applying, in order: " <> vcat (collect s)
     where
      collect :: Rule -> [Doc ann]
      collect (Sequence a1 a2) = collect a1 ++ collect a2
      collect r = [nest 4 $ prt 0 r]
    prt 0 alt@(Alternative _ _) = "Either" <> vcat (collect alt)
     where
      collect :: Rule -> [Doc ann]
      collect (Alternative a1 a2) = collect a1 ++ collect a2
      collect r = [nest 4 $ prt 0 r]
    prt _ alt@(Alternative _ _) = parens (prt 0 alt)
    prt _ Accept = "Accepting all names"
