{-# LANGUAGE OverloadedStrings #-}

module BNFC.Utils.Text1
  ( Text1
  , fromText
  , newUnsafe
  , new
  , uncons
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
  ) where

import Data.List.NonEmpty (NonEmpty (..), toList)
import Data.Maybe (fromJust)
import Data.Text (Text, pack, unpack)
import Data.Text qualified as T
import Prelude (Char, Eq, Maybe (..), Ord, Show (show), String, error, uncurry, ($), (.))

import BNFC.Utils.List1 (List1, String1)
import BNFC.Utils.Pretty

newtype Text1 = Text1 Text deriving (Eq, Ord)

instance Pretty Text1 where
  pretty (Text1 t) = pretty t

instance Show Text1 where
  show (Text1 t) = unpack t

newUnsafe :: Text -> Text1
newUnsafe "" = error "Text1.newUnsafe: Empty Text"
newUnsafe t = Text1 t

new :: Char -> String -> Text1
new c s = Text1 $ pack (c : s)

head :: Text1 -> Char
head (Text1 t) = T.head t

uncons :: Text1 -> (Char, Text)
uncons (Text1 t) = fromJust . T.uncons $ t

unconsString :: Text1 -> (Char, String)
unconsString (Text1 t) = (c, unpack s)
 where
  (c, s) = fromJust . T.uncons $ t

fromText :: Text -> Maybe Text1
fromText "" = Nothing
fromText t = Just $ Text1 t

toText :: Text1 -> Text
toText (Text1 t) = t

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
