module BNFC.Interface.Rename.Pattern (Pattern (..), union, intersection, matches) where

import Data.Set qualified as S
import Data.Text qualified as T

import BNFC.Prelude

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
