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
  ) where

import Data.Text
import Prelude
  ( Char
  , Double
  , Float
  , Int
  , Integer
  , Maybe (..)
  , Show (..)
  , String
  , fmap
  , ($)
  , (.)
  )

import BNFC.Utils.List1 (String1, pattern (:|))
import BNFC.Utils.Text1 (Text1, asText)

class ToText a where
  toText :: a -> Text

instance ToText Integer where
  toText = pack . show
  {-# INLINE toText #-}

instance ToText Int where
  toText = pack . show
  {-# INLINE toText #-}

instance ToText Float where
  toText = pack . show
  {-# INLINE toText #-}

instance ToText Double where
  toText = pack . show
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

instance ToText Text1 where
  toText = asText
  {-# INLINE toText #-}

separate :: Text -> Text -> Text -> Text
separate s l r = concat [l, s, r]

enclose :: Text -> Text -> Text
enclose s = encircle s s

encircle :: Text -> Text -> Text -> Text
encircle lhs rhs inner = concat [lhs, inner, rhs]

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
