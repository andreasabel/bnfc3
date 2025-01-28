module Rename (Rule (..), custom, Pattern (..), startsWith, endsWith, rejecting, prepending, renaming) where

import BNFC.Prelude
import Data.List (find, isPrefixOf, isSuffixOf)

-- | A rule that either accepts, rejects or modifies a given rule label or
-- category name
newtype Rule = RR (String -> Maybe String)

-- | Combining rules with semigroup uses the first rule first to change and
-- possibly reject, and then uses the second rule. @>=>@.
instance Semigroup Rule where
  (<>) (RR a) (RR b) = RR $ a >=> b

instance Monoid Rule where
  mempty = RR Just

custom :: (String -> Maybe String) -> Rule
custom = RR

-- | A pattern may either match against a String, or not. If it does, it
-- @accept@s the string
class Pattern a where
  accepts :: a -> String -> Bool

-- | Any arbitrary @String -> Bool@ function may be used as a Pattern
instance Pattern (String -> Bool) where
  accepts = ($)

-- | A String can be used as a pattern for the same string
instance Pattern String where
  accepts = (==)

-- | A list of strings accepts all strings which are contained within
instance Pattern [String] where
  accepts = flip elem

-- | @startsWith@ and @endsWith@ are patterns that matches strings that starts
-- with/ends with the given string
startsWith, endsWith :: String -> String -> Bool
startsWith = isPrefixOf
endsWith = isSuffixOf

-- instance (Pattern a) => Pattern [a] where
--  matches pats s = (any (`matches` s) pats)

-- | This rule rejects all strings matching the given pattern (a string, list
-- of strings, or arbitrary @String -> Bool@ function)
rejecting :: (Pattern a) => a -> Rule
rejecting pat = RR $ \x -> if pat `accepts` x then Nothing else Just x

-- | This rule prepends all strings matching the given pattern (a string, list
-- of strings, or arbitrary @String -> Bool@ function) with the given string.
-- @prepending ["True", "False"] "T"@ will map @"True" -> "TTrue"@ and
-- @"False" -> "TFalse"@
prepending :: (Pattern a) => a -> String -> Rule
prepending pat prep = RR $ \x -> Just $ if pat `accepts` x then prep <> x else x

-- | This rule contains pattern-string pairs, and it replaces any string
-- matching any pattern with the string in the pair.
-- @renaming [("True", "TTrue"), ("False", "FFalse")]@ renames
-- True to TTrue and False to FFalse.
renaming :: (Pattern a) => [(a, String)] -> Rule
renaming pats = RR $ \x -> Just $ maybe x snd (find ((`accepts` x) . fst) pats)
