{-# LANGUAGE OverloadedStrings #-}

module BNFC.Backend.CommonInterface.Rename
  ( decide
  , Rule (..)
  , Decision (..)
  , Pattern (..)
  , Transformation (..)
  , hasPrefix
  , hasSuffix
  ) where

import Data.List (find, isPrefixOf, isSuffixOf)
import Data.Map qualified as M
import Data.Set qualified as S
import Data.Text qualified as T

import BNFC.Prelude
import BNFC.Utils.Text1 (toText)

decide :: Rule -> Text1 -> Decision
decide Accept _ = Unchanged
decide (Renaming map) text = case M.lookup text map of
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

data Decision = Unchanged | Rejected | Changed Text1

-- | A rename rule that either accepts, rejects, or changes the name of a
-- function, label, or category.
data Rule
  = -- | Contains mappings from strings to strings that should be renamed. If
    -- a string isn't in the map, the string is accepted
    Renaming (M.Map Text1 Text1)
  | -- | Modifies everything matching the pattern according to the given transformation
    Modifying Pattern Transformation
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

data Pattern
  = -- | This pattern matches if the tested text is in the set
    Set (S.Set Text1)
  | -- | This pattern always matches
    Always
  | -- | This pattern matches if the text starts with the given prefix
    Prefix Text
  | -- | This pattern matches if the text ends with the given suffix
    Suffix Text
  | -- | This pattern matches if the text doesn't match the inner pattern
    Inverse Pattern
  | -- | This pattern matches if the text matches either the first or the second pattern
    Union Pattern Pattern
  | -- | This pattern matches if the text matches both the first and the second pattern
    Intersection Pattern Pattern

union :: Pattern -> Pattern -> Pattern
union (Set s1) (Set s2) = Set (S.union s1 s2)
union Always _ = Always
union _ Always = Always
union p1 p2 = Union p1 p2

intersection :: Pattern -> Pattern -> Pattern
intersection (Set s1) (Set s2) = Set (S.intersection s1 s2)
intersection Always p2 = p2
intersection p1 Always = p1
intersection p1 p2 = Intersection p1 p2

hasPrefix :: Text -> Pattern
hasPrefix "" = Always
hasPrefix t = Prefix t

hasSuffix :: Text -> Pattern
hasSuffix "" = Always
hasSuffix t = Suffix t

matches :: Pattern -> Text1 -> Bool
matches Always _ = True
matches (Set s) t = S.member t s
matches (Prefix pref) t = T.isPrefixOf pref (toText t)
matches (Suffix suff) t = T.isSuffixOf suff (toText t)
matches (Inverse pat) t = not (matches pat t)
matches (Union p1 p2) t = matches p1 t || matches p2 t
matches (Intersection p1 p2) t = matches p1 t && matches p2 t

-- | Transformation of labels, categories, or definitions.
data Transformation
  = -- | Prepends some text to the name
    Prepending Text
  | -- | Appends some text to the name
    Appending Text

transform :: Transformation -> Text1 -> Text1
transform (Prepending t1) t2 = t1 ?++ t2
transform (Appending t2) t1 = t1 ++? t2
