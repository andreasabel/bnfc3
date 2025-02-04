module BNFC.Backend.CommonInterface.Rename
  ( runRule
  , Rule (..)
  , custom
  , Decision (..)
  , Pattern (..)
  , startsWith
  , endsWith
  , rejecting
  , prepending
  , renaming
  ) where

import Data.List (find, isPrefixOf, isSuffixOf)

import BNFC.Prelude

runRule :: Rule -> String1 -> Decision
runRule (RR f) = f

data Decision = Unchanged | Rejected | Changed String1

-- | A rule that either accepts, rejects or modifies a given rule label or
-- category name
newtype Rule = RR (String1 -> Decision)

-- | Combining rules with semigroup uses the first rule first to change and
-- possibly reject, and then uses the second rule. @>=>@.

{-
instance Semigroup Rule where
  (<>) (RR a) (RR b) = RR $ a >=> b

instance Monoid Rule where
  mempty = RR (const Unchanged)
-}

custom :: (String1 -> Maybe String1) -> Rule
custom f = RR $ \x -> case f x of
  Nothing -> Rejected
  Just x' | x == x' -> Unchanged
  Just x' -> Changed x'

-- | A pattern may either match against a String, or not. If it does, it
-- @accept@s the string
class Pattern a where
  accepts :: a -> String1 -> Bool

-- | Any arbitrary @String -> Bool@ function may be used as a Pattern
instance Pattern (String1 -> Bool) where
  accepts = ($)

-- | A String can be used as a pattern for the same string
instance Pattern String1 where
  accepts = (==)

-- | A list of strings accepts all strings which are contained within
instance Pattern [String1] where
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
rejecting :: Pattern a => a -> Rule
rejecting pat = RR $ \x -> if pat `accepts` x then Rejected else Unchanged

-- | This rule prepends all strings matching the given pattern (a string, list
-- of strings, or arbitrary @String -> Bool@ function) with the given string.
-- @prepending ["True", "False"] "T"@ will map @"True" -> "TTrue"@ and
-- @"False" -> "TFalse"@
-- TODO: Change to String
prepending :: Pattern a => a -> String1 -> Rule
prepending pat prep = RR $ \x -> if pat `accepts` x then Changed (prep <> x) else Unchanged

-- | This rule contains pattern-string pairs, and it replaces any string
-- matching any pattern with the string in the pair.
-- @renaming [("True", "TTrue"), ("False", "FFalse")]@ renames
-- True to TTrue and False to FFalse.
renaming :: Pattern a => [(a, String1)] -> Rule
renaming pats = custom $ \x -> Just $ maybe x snd (find ((`accepts` x) . fst) pats)

{-
data Log = UserMessage String | Log String | Warning String

userMessage :: Log -> Maybe String
userMessage (UserMessage s) = Just s
userMessage _ = Nothing

getUserMessages :: [Log] -> [String]
getUserMessages = mapMaybe userMessage
-}
