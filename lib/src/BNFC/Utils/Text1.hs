{-# LANGUAGE OverloadedStrings #-}

module BNFC.Utils.Text1
  ( Text1
  , fromText
  , newUnsafe
  , new
  , uncons
  , cons
  , unconsString
  , fromText
  , toText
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
  , ToText (..)
  , (<?>)
  , singleton
  , uncons1
  , mapHeadTail
  ) where

import Control.Arrow ((***))
import Data.List.NonEmpty (NonEmpty (..), toList)
import Data.Maybe (fromJust)
import Data.Text (Text, pack, unpack)
import Data.Text qualified as T
import Prelude (Char, Eq, Maybe (..), Ord, Show (show), String, error, id, uncurry, ($), (.))

import BNFC.Utils.List1 (String1)
import BNFC.Utils.Pretty
import BNFC.Utils.Tuple (mapFst)

class ToText a where
  toText :: a -> Text

instance ToText Text where
  toText = id

instance ToText Text1 where
  toText (Text1 t) = t

-- Unsafe unless at least one term is non-empty (Text1)
class Text1Append a b where
  (<?>) :: a -> b -> Text1
  infixr 5 <?>

instance ToText a => Text1Append a Text1 where
  (<?>) a (Text1 t) = Text1 $ toText a <> t

instance ToText b => Text1Append Text1 b where
  (<?>) (Text1 t) b = Text1 $ t <> toText b

newtype Text1 = Text1 Text deriving (Eq, Ord)

instance Pretty Text1 where
  pretty (Text1 t) = pretty t

instance Show Text1 where
  show (Text1 t) = unpack t

newUnsafe :: Text -> Text1
newUnsafe "" = error "Text1.newUnsafe: Empty Text"
newUnsafe t = Text1 t

singleton :: Char -> Text1
singleton = Text1 . T.singleton

new :: Char -> String -> Text1
new c s = Text1 $ pack (c : s)

head :: Text1 -> Char
head (Text1 t) = T.head t

uncons :: Text1 -> (Char, Text)
uncons (Text1 t) = (T.head t, T.tail t)

uncons1 :: Text1 -> (Text1, Text)
uncons1 (Text1 t) = mapFst Text1 $ T.splitAt 1 t

cons :: ToText a => Char -> a -> Text1
cons c = Text1 . T.cons c . toText
infixr 5 `cons`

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

toUpper :: Text1 -> Text1
toUpper (Text1 t) = Text1 (T.toUpper t)

toLower :: Text1 -> Text1
toLower (Text1 t) = Text1 (T.toLower t)

reverse :: Text1 -> Text1
reverse (Text1 t) = Text1 (T.reverse t)

map :: (Char -> Char) -> Text1 -> Text1
map f (Text1 t) = Text1 (T.map f t)

mapHeadTail :: (Char -> Char) -> (Char -> Char) -> Text1 -> Text1
mapHeadTail f g (Text1 t) = Text1 . uncurry (<>) . (T.map f *** T.map g) . T.splitAt 1 $ t
