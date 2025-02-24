-- | Splits an identifier into constituents, i.e. "FooBarBaz" to ["Foo", "Bar", "Baz"], and formats
-- it according to a given pre-existing or custom naming convention. This interface is designed
-- such that it maps from and to non-empty identifiers.
module BNFC.Interface.Rename.Constituents where

import Data.List (intersperse)
import Data.List.NonEmpty qualified as NE
import Data.Text qualified as T

import BNFC.Prelude hiding (reverse)
import BNFC.Utils.Text (AsText (..))
import BNFC.Utils.Text qualified as T
import BNFC.Utils.Text1 qualified as T1

-- | Checks whether the given character is a constituent separator, that is, a character that is
-- used to separate constituents (words) in an identifier. Separators are @_@, @-@ and @ @ (space).
constituentSeparator :: Char -> Bool
constituentSeparator = flip elem ['_', '-', ' ']

-- | Splits the text at the next constituent boundary, which is either:
-- - Any @constituentSeparator@. In this case, the separator (and possibly more following it) is
--   stripped from the rest of the string.
-- - An uppercase character, if the constituent doesn't end with an uppercase character, or
-- - An uppercase character that is followed by a lowercase character, if the
--   constituent ends with an uppercase character
-- - The end of the string
--
-- If there is any input remaining, the Right case is returned with the constituent and the
-- remaining input. If there is not, the Left case is returned with just the constituent.
--
-- Note that the input string should *not* start with a @constituentSeparator@, since that will
-- lead to weird behaviour.
--
-- >>> splitConstituent (newUnsafe "foo")
-- Left "foo"
--
-- >>> splitConstituent (newUnsafe "fooBarBaz")
-- Right ("foo", "BarBaz")
--
-- >>> splitConstituent (newUnsafe "foo_bar_baz")
-- Right ("foo", "bar_baz")
--
-- >>> splitConstituent (newUnsafe "foo____bar")
-- Right ("foo", "bar")
--
-- >>> splitConstituent (newUnsafe "BNFC")
-- Left "BNFC"
--
-- >>> splitConstituent (newUnsafe "BNFCParser")
-- Right ("BNFC", "Parser")

-- Note: Could possibly change signature to @String1 -> Either Text1 (Text1, String1)@
splitConstituent :: Text1 -> Either Text1 (Text1, Text1)
splitConstituent =
  uncurry (maybeCombine (,)) . mapSnd T1.fromText . uncurry go . T1.uncons1
 where
  -- splitConstituent input = result

  -- (head, tail) = uncons input
  -- (first, rest) = go (head :| []) (unpack tail)
  -- result = case T1.fromString rest of
  --   Nothing -> Left first
  --   Just r -> Right (first, r)

  uncons2 :: Text -> Maybe (Char, Char, Text)
  uncons2 t = do
    (c, t') <- T.uncons t
    (c', t'') <- T.uncons t'
    return (c, c', t'')

  -- The main loop.
  --
  -- First argument is the accumulated constituent, in reverse, which is always
  -- nonempty s ince it starts with the first character of the string.
  --
  -- The second argument is the string to possibly pick more characters from
  go :: Text1 -> Text -> (Text1, Text)
  go xs ys =
    let x = T1.head xs
     in case uncons2 ys of
          -- Special case:
          --  - if constituent ends in an uppercase character, AND
          --  - the 2nd character in the input string is lowercase
          --    (i.e. we are at BNFC|Parser)
          -- then, we are also done
          Just (y, y', _) | isUpper x && isUpper y && isLower y' -> (T1.reverse xs, ys)
          _ -> case T.uncons ys of
            -- If we have a constituent separator, we are done! Reverse the string
            Just (y, ys') | constituentSeparator y -> (T1.reverse xs, T.dropWhile constituentSeparator ys')
            -- If last char is not uppercase, and next char is uppercase, we are done!
            Just (y, _) | not (isUpper x) && isUpper y -> (T1.reverse xs, ys)
            -- Otherwise, pick the character
            Just (y, ys') -> go (y `T1.cons` xs) ys'
            -- If no more characters, we are done!
            Nothing -> (T1.reverse xs, "")

-- go :: String1 -> String -> (String1, String)
-- -- If no more characters, we are done!
-- go xs [] = (reverse xs, [])
-- -- Special case:
-- --  - if constituent ends in an uppercase character, AND
-- --  - the 2nd character in the input string is lowercase
-- --    (i.e. we are at BNFC|Parser)
-- -- then, we are also done
-- go (x :| xs) (y : y2 : ys) | isUpper x && isUpper y && isLower y2 = (reverse (x :| xs), y : y2 : ys)
-- -- Otherwise, do any of these (note, this is exhaustive since both arguments are non-empty):
-- go (x :| xs) (y : ys)
--   -- If we have a constituent separator, we are done! Reverse the string
--   | constituentSeparator y = (reverse (x :| xs), dropWhile constituentSeparator ys)
--   -- If last char is not uppercase, and next char is uppercase, we are done!
--   | not (isUpper x) && isUpper y = (reverse (x :| xs), y : ys)
--   -- Otherwise, pick the character
--   | otherwise = go (y :| x : xs) ys

-- | Splits a string into constituents, retrieved by @splitConstituent@. This includes the most
-- common "word boundaries" in identifiers.
--
-- >>> splitIntoConstituents (newUnsafe "abc")
-- ["abc"]
--
-- >>> splitIntoConstituents (newUnsafe "Abc123")
-- ["Abc123"]
--
-- >>> splitIntoConstituents (newUnsafe "WhySoSerious")
-- ["Why","So","Serious"]
--
-- >>> splitIntoConstituents (newUnsafe "why_so_serious_123")
-- ["why","so","serious","123"]
--
-- >>> splitIntoConstituents (newUnsafe "why-so-serious123")
-- ["why","so","serious123"]
--
-- Some corner cases:
--
-- >>> splitIntoConstituents (newUnsafe "LBNFParser")
-- ["LBNF","Parser"]
--
-- >>> splitIntoConstituents (newUnsafe "aLBNFParser")
-- ["a","LBNF","Parser"]
--
-- >>> splitIntoConstituents (newUnsafe "ILoveNY")
-- ["I","Love","NY"]
splitIntoConstituents :: Text1 -> List1 Text1
splitIntoConstituents = go . splitConstituent
 where
  go :: Either Text1 (Text1, Text1) -> List1 Text1
  go (Left a) = a :| []
  go (Right (a, b)) = a :| (toList . go . splitConstituent $ b)

-- | Naming convention for an identifier
data NamingConvention
  = -- | @snake_case_identifier@
    SnakeCase
  | -- | @SCREAMING_SNAKE_CASE@
    ScreamingSnakeCase
  | -- | @camelCaseIdentifier@. Words in all uppercase will be left as is, @thisBNFCParserIsGood@ (except for the first word)
    CamelCase
  | -- | @camelCaseIdentifier@. Words in all uppercase will still obey the rules: @thisBnfcParserIsGood@
    StrictCamelCase
  | -- | @PascalCaseIdentifier@. Words in all uppercase will be left as is, @ThisBNFCParserIsGood@
    PascalCase
  | -- | @PascalCaseIdentifier@. Words in all lowercase will still obey the rules: @thisBnfcParserIsGood@
    StrictPascalCase
  | -- | @kebab-case-identifier@ (also known as skewer-case)
    KebabCase
  | -- | @SCREAMING-KEBAB-CASE@
    ScreamingKebabCase

-- | Information about a naming convention. You may create entirely custom naming conventions, if
-- you wish.
data NamingConventionData = NCD
  { separator :: Text
  -- ^ The (possibly empty) text to add inbetween each constituent
  , constituentFormat :: List1 ConstituentFormat
  -- ^ A list with formats to apply to each constituent. This will be zipped with the constituents.
  -- This list needs to be infinite to keep each constituent, since if it only contains N formats,
  -- only the first N constituents will be formatted. It is convenient to create this using
  -- @Data.List.NonEmpty.Repeat@, or, to apply a different format to the first constituent, using
  -- @firstFormat :| repeat restFormat@. There must be at least one format to ensure the formatted
  -- identifier is non-empty.
  }
  deriving (Eq, Show)

-- | Gets the data for a standard naming convention
namingConventionData :: NamingConvention -> NamingConventionData
namingConventionData SnakeCase = NCD "_" (NE.repeat Lowercase)
namingConventionData ScreamingSnakeCase = NCD "_" (NE.repeat Uppercase)
namingConventionData CamelCase = NCD "" (Lowercase :| repeat InitUpper)
namingConventionData StrictCamelCase = NCD "" (Lowercase :| repeat OneUpper)
namingConventionData PascalCase = NCD "" (NE.repeat InitUpper)
namingConventionData StrictPascalCase = NCD "" (NE.repeat OneUpper)
namingConventionData KebabCase = NCD "-" (NE.repeat Lowercase)
namingConventionData ScreamingKebabCase = NCD "-" (NE.repeat Uppercase)

-- | Formats an identifier according to the given naming convention
formatIdentifier :: NamingConvention -> Text1 -> Text1
formatIdentifier nc = formatIdentifierRules (namingConventionData nc)

-- | Formats an identifier according to the given rules
formatIdentifierRules :: NamingConventionData -> Text1 -> Text1
formatIdentifierRules (NCD separator format) text = foldl (<?>) h rest
 where
  constituents = splitIntoConstituents text
  (h :| t) = NE.zipWith formatConstituent format constituents
  rest = separator : intersperse separator (asText <$> t)

-- | How to format one constituent (word) of an identifier
data ConstituentFormat
  = -- | @UPPERCASE@ formatting
    Uppercase
  | -- | @lowercase@ formatting
    Lowercase
  | -- | @First@ character is uppercase
    OneUpper
  | -- | @First@ character is uppercase. If the constituent starts with multiple uppercase
    -- characters, all of them will be uppercase.
    InitUpper
  deriving (Eq, Show)

-- | Formats one word according to the given format
formatConstituent :: ConstituentFormat -> Text1 -> Text1
formatConstituent = \case
  Uppercase -> T1.toUpper
  Lowercase -> T1.toLower
  OneUpper -> oneUpper
  InitUpper -> \t1 ->
    let (prefix, suffix) = T.span isUpper . T.asText $ t1
     in if T.null prefix
          then oneUpper t1
          else T1.newUnsafe $ prefix <> T.toLower suffix
 where
  oneUpper = T1.mapHeadTail toUpper toLower
