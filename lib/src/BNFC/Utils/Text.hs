module BNFC.Utils.Text
  ( ToText (..)
  , separate
  , enclose
  , encircle
  , maybe
  , fromMaybe
  , spacel
  , spacer
  , unparagraphs
  , uncsv
  , uncsvs
  , concatParagraphs
  , spacelN
  , quote
  , nonNullMap
  , quot
  , (<$?>)
  , nl
  , nr
  , parens
  , AsText (..)
  , fromBool
  ) where

import Data.Text
import Prelude
  ( Bool (..)
  , Char
  , Double
  , Float
  , Int
  , Integer
  , Maybe (..)
  , Show (..)
  , String
  , flip
  , fmap
  , id
  , otherwise
  , ($)
  , (.)
  )

import BNFC.Utils.Functor
import BNFC.Utils.List1 (String1, pattern (:|))

-- | Converts a type to 'Data.Text.Text'. It should only be
-- implemented on types where such a conversion can be done
-- efficiently.
class AsText a where
  asText :: a -> Text

instance AsText Text where
  asText = id
  {-# INLINE asText #-}

class ToText a where
  toText :: a -> Text

instance ToText Integer where
  toText = pack . Prelude.show
  {-# INLINE toText #-}

instance ToText Int where
  toText = pack . Prelude.show
  {-# INLINE toText #-}

instance ToText Float where
  toText = pack . Prelude.show
  {-# INLINE toText #-}

instance ToText Double where
  toText = pack . Prelude.show
  {-# INLINE toText #-}

instance ToText Char where
  toText = singleton
  {-# INLINE toText #-}

instance ToText String where
  toText = pack
  {-# INLINE toText #-}

instance ToText String1 where
  toText (c :| cs) = pack $ c : cs
  {-# INLINE toText #-}

separate :: Text -> Text -> Text -> Text
separate s l r = concat [l, s, r]

enclose :: Text -> Text -> Text
enclose s = encircle s s

encircle :: Text -> Text -> Text -> Text
encircle lhs rhs inner = concat [lhs, inner, rhs]

fromBool :: Bool -> Text -> Text
fromBool True t = t
fromBool False _ = ""

fromMaybe :: Maybe Text -> Text
fromMaybe (Just t) = t
fromMaybe _ = ""

maybe :: (Text -> Text) -> Maybe Text -> Text
maybe f (Just t) = f t
maybe _ Nothing = ""

spacel :: Text -> Text
spacel t = append " " t

spacer :: Text -> Text
spacer t = append t " "

unparagraphs :: [Text] -> Text
unparagraphs = intercalate "\n\n"

uncsv :: [Text] -> Text
uncsv = intercalate ","

uncsvs :: [Text] -> Text
uncsvs = intercalate ", "

concatParagraphs :: [[Text]] -> Text
concatParagraphs = unparagraphs . fmap unlines

-- | Prepends a number of spaces to a text, if it is non-empty
spacelN :: Int -> Text -> Text
spacelN n t = append (replicate n " ") <$?> t

concatMapParagraphs :: (Text -> Text) -> [[Text]] -> Text
concatMapParagraphs f = concatParagraphs . ffmap f

infixl 5 <$?>

-- | Maps a function onto a text if the text is non-empty
(<$?>) :: (Text -> Text) -> Text -> Text
f <$?> t
  | null t = empty
  | otherwise = f t

nonNullMap :: (Text -> Text) -> Text -> Text
nonNullMap = (<$?>)

-- | Adds quotes @""@ around a string
quote :: Text -> Text
quote = enclose "\""

-- | Like 'quote' but not as wide
quot :: Text -> Text
quot = enclose "'"

nl :: Text -> Text
nl = append "\n"

nr :: Text -> Text
nr = flip append "\n"

parens :: Text -> Text
parens = encircle "(" ")"
