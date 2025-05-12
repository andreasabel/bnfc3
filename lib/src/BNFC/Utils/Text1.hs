{-# LANGUAGE OverloadedStrings #-}

module BNFC.Utils.Text1
  ( Text1
  , fromText
  , newUnsafe
  , text1
  , uncons
  , cons
  , unconsString
  , fromString
  , toString
  , fromString1
  , toString1
  , (++?)
  , (?++)
  , append
  , head
  , toUpper
  , toLower
  , reverse
  , map
  , (<?>)
  , singleton
  , uncons1
  , mapHeadTail
  , replace
  ) where

import Control.Arrow ((***))
import Data.List.NonEmpty (NonEmpty (..), toList)
import Data.Maybe (fromJust)
import Data.Text (Text, pack, unpack)
import Data.Text qualified as T
import Prelude
  ( Char
  , Eq
  , Maybe (..)
  , Monoid
  , Ord
  , Semigroup
  , Show (show)
  , String
  , error
  , id
  , uncurry
  , ($)
  , (.)
  )

import BNFC.Utils.List1 (String1)
import BNFC.Utils.Pretty
import BNFC.Utils.Text (AsText (..), ToText (..))
import BNFC.Utils.Tuple (mapFst)

instance AsText Text1 where
  asText (Text1 t) = t
  {-# INLINE asText #-}

instance ToText Text1 where
  toText = asText
  {-# INLINE toText #-}

-- Unsafe unless at least one term is non-empty (Text1)
class Text1Append a b where
  -- | Appends two elements, obtaining a 'Text1'. It has
  -- the samè associativty and priority, @infixr 5@, as
  -- 'Data.List.(++)', however 'Data.Semigroup.(<>)'
  -- has priority 6
  (<?>) :: a -> b -> Text1

  infixr 5 <?>

instance AsText a => Text1Append a Text1 where
  (<?>) a (Text1 t) = Text1 $ asText a <> t

instance AsText b => Text1Append Text1 b where
  (<?>) (Text1 t) b = Text1 $ t <> asText b

-- | A non-empty variant of 'Data.Text.Text'.
newtype Text1 = Text1 Text deriving (Eq, Monoid, Ord, Semigroup)

instance Pretty Text1 where
  pretty (Text1 t) = pretty t

instance Show Text1 where
  show (Text1 t) = unpack t

-- | Construct a 'Text1' from a non-empty 'Data.Text.Text'.
-- The function is partial and it will raise an error
-- if the supplied 'Data.Text.Text' is empty.
newUnsafe :: Text -> Text1
newUnsafe "" = error "Text1.newUnsafe: Empty Text"
newUnsafe t = Text1 t

-- | Construct a 'Text1' from a 'Char'.
singleton :: Char -> Text1
singleton = Text1 . T.singleton

-- | Construct a 'Text1' from a 'Char' and a 'String'.
text1 :: Char -> String -> Text1
text1 c s = Text1 $ pack (c : s)

-- | Returns the head of the 'Text1'.
head :: Text1 -> Char
head (Text1 t) = T.head t

-- | Decompose a list into its head and tail, where the former is in
uncons :: Text1 -> (Char, Text)
uncons (Text1 t) = (T.head t, T.tail t)

-- | Decompose a list into its head and tail, where the former is in
--   the form of a singleton @'Text1'@.
uncons1 :: Text1 -> (Text1, Text)
uncons1 (Text1 t) = mapFst Text1 $ T.splitAt 1 t

cons :: AsText a => Char -> a -> Text1
cons c = Text1 . T.cons c . asText
infixr 5 `cons` -- same priority as Data.Text.cons

unconsString :: Text1 -> (Char, String)
unconsString (Text1 t) = (c, unpack s)
 where
  (c, s) = fromJust . T.uncons $ t

fromText :: Text -> Maybe Text1
fromText "" = Nothing
fromText t = Just $ Text1 t

fromString :: String -> Maybe Text1
fromString "" = Nothing
fromString s = Just . Text1 . pack $ s

toString :: Text1 -> String
toString (Text1 s) = unpack s

fromString1 :: String1 -> Text1
fromString1 = Text1 . pack . toList

toString1 :: Text1 -> String1
toString1 text = uncurry (:|) $ unconsString text

(++?) :: Text1 -> Text -> Text1
(Text1 t) ++? text = Text1 (T.append t text)

(?++) :: Text -> Text1 -> Text1
text ?++ (Text1 t) = Text1 (T.append text t)

append :: Text1 -> Text1 -> Text1
append (Text1 a) (Text1 b) = Text1 (T.append a b)

-- | /O(n)/ Convert a string to upper case, using simple case conversion.
-- The same as 'Data.Text.toUpper'.
--
-- The result string may be longer than the input string. For instance,
-- the German "ß" (eszett, U+00DF) maps to the two-letter sequence "SS".
toUpper :: Text1 -> Text1
toUpper (Text1 t) = Text1 (T.toUpper t)

-- | /O(n)/ Convert a string to lower case, using simple case
-- conversion.
-- The same as 'Data.Text.toLower'.
--
-- The result string may be longer than the input string.  For
-- instance, \"&#x130;\" (Latin capital letter I with dot above,
-- U+0130) maps to the sequence \"i\" (Latin small letter i, U+0069)
-- followed by \" &#x307;\" (combining dot above, U+0307).
toLower :: Text1 -> Text1
toLower (Text1 t) = Text1 (T.toLower t)

reverse :: Text1 -> Text1
reverse (Text1 t) = Text1 (T.reverse t)

map :: (Char -> Char) -> Text1 -> Text1
map f (Text1 t) = Text1 (T.map f t)

-- | Applies a map @f@ on the first 'Char' in a 'Text1' and a
-- map @g@ on the (possibly empty) remaining sequence of 'Char's.
--
-- Equivalent to @'cons' '.' (f 'Control.Arrow.***' 'map' g) '.' 'uncons'@.
mapHeadTail :: (Char -> Char) -> (Char -> Char) -> Text1 -> Text1
mapHeadTail f g (Text1 t) = Text1 . uncurry (<>) . (T.map f *** T.map g) . T.splitAt 1 $ t

-- | Replaces Text1s with other Text1s. Like 'replace' for Text
replace
  :: Text1
  -- ^ Text to search for
  -> Text1
  -- ^ Text to replace with
  -> Text1
  -- ^ Text to replace in
  -> Text1
replace (Text1 a) (Text1 b) (Text1 c) = newUnsafe $ T.replace a b c
