module BNFC.Interface.Rename.Pattern
  ( Pattern (..)
  , never
  , hasPrefix
  , hasSuffix
  , optimizePattern
  , matches
  , setPattern
  ) where

import Data.Set qualified as S
import Data.Text qualified as T

import BNFC.Prelude

-- | A pattern that either matches a @Text1@, or don't. The patterns are designed to be efficient at
-- matching strings
data Pattern
  = -- | This pattern matches if the tested text is in the set
    Set (S.Set Text1)
  | -- | This pattern always matches
    Always
  | -- | This pattern matches if the text starts with the given prefix. Convenience constructor
    -- 'hasPrefix' plays better with overloaded strings.
    Prefix Text1
  | -- | This pattern matches if the text ends with the given suffix. Convenience constructor
    -- 'hasSuffix' plays better with overloaded strings.
    Suffix Text1
  | -- | This pattern matches if the text doesn't match the inner pattern
    Inverse Pattern
  | -- | This pattern matches if the text matches either the first or the second pattern
    Union Pattern Pattern
  | -- | This pattern matches if the text matches both the first and the second pattern
    Intersection Pattern Pattern
  deriving (Eq, Show)

-- | Optimizes a pattern, by distributing intersections over unions, combining sets, etc
optimizePattern :: Pattern -> Pattern
optimizePattern (Inverse i) = case optimizePattern i of
  -- De Morgan
  (Union a b) -> optimizePattern (Intersection (Inverse a) (Inverse b))
  (Intersection a b) -> optimizePattern (Union (Inverse a) (Inverse b))
  Always -> never
  -- Cancel inverse
  (Inverse x) -> optimizePattern x
  (Set x) -> if x == S.empty then Always else Inverse (Set x)
  x -> Inverse x
optimizePattern (Intersection lhs rhs) = case (optimizePattern lhs, optimizePattern rhs) of
  (Always, p) -> p
  (p, Always) -> p
  -- Distribute intersection over union
  (Union a b, c) -> optimizePattern (Union (Intersection a c) (Intersection b c))
  (a, Union b c) -> optimizePattern (Union (Intersection a b) (Intersection a c))
  -- Intersect sets
  (Set a, Set b) -> Set (S.intersection a b)
  (a, b) -> Intersection a b
optimizePattern (Union lhs rhs) = case (optimizePattern lhs, optimizePattern rhs) of
  (Always, _) -> Always
  (_, Always) -> Always
  -- Union sets
  (Set a, Set b) -> Set (S.union a b)
  (a, b) -> Union a b
optimizePattern Always = Always
optimizePattern o@(Set _) = o
optimizePattern o@(Prefix _) = o
optimizePattern o@(Suffix _) = o

never :: Pattern
never = Set S.empty

-- | Matches text if it starts with the given text
hasPrefix :: Text -> Pattern
hasPrefix = maybe Always Prefix . fromText

-- | Matches text if it ends with the given text
hasSuffix :: Text -> Pattern
hasSuffix = maybe Always Suffix . fromText

-- | Checks if a pattern matches some text
matches :: Pattern -> Text1 -> Bool
matches Always _ = True
matches (Set s) t = S.member t s
matches (Prefix pref) t = T.isPrefixOf (asText pref) (asText t)
matches (Suffix suff) t = T.isSuffixOf (asText suff) (asText t)
matches (Inverse pat) t = not (matches pat t)
matches (Union p1 p2) t = matches p1 t || matches p2 t
matches (Intersection p1 p2) t = matches p1 t && matches p2 t

setPattern :: [Text] -> Pattern
setPattern = Set . S.fromList . mapMaybe fromText

-- "Renaming <pretty pattern>"
instance Pretty Pattern where
  pretty = prt 0
   where
    prt :: forall ann. Int -> Pattern -> Doc ann
    prt _ (Set s) = if S.null s then "no names" else "the names" <+> hsep (map quote (S.toList s))
    prt _ (Prefix pref) = "names starting with" <+> quote pref
    prt _ (Suffix suff) = "names ending with" <+> quote suff
    prt _ Always = "all names"
    prt _ (Inverse p) = "names not fulfilling" <+> quote p
    prt _ u@(Union _ _) = "any of these:" <> vcat (collect u)
     where
      collect :: Pattern -> [Doc ann]
      collect (Union a1 a2) = collect a1 ++ collect a2
      collect p = [nest 4 $ prt 0 p]
    prt _ i@(Intersection _ _) = "names that are (all of these):" <> vcat (collect i)
     where
      collect :: Pattern -> [Doc ann]
      collect (Intersection a1 a2) = collect a1 ++ collect a2
      collect p = [nest 4 $ prt 0 p]
