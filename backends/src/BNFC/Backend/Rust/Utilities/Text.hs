{-# LANGUAGE QuasiQuotes #-}

module BNFC.Backend.Rust.Utilities.Text where

import BNFC.Prelude
import BNFC.Types.Regex
import Data.String.Interpolate (i)
import Data.Text qualified as Text

import BNFC.Backend.Rust.Utilities.Regex

-- | Removes an optional @r#@ prefix from a string.
unescape :: Text -> Text
unescape t = if "r#" `Text.isPrefixOf` t then Text.drop 2 t else t

newtype RawRustString = RRS {raw :: Text} deriving (Eq, Ord)

instance AsText RawRustString where
  asText = raw

instance Show RawRustString where
  show = Text.unpack . raw

rawStringIfNeeded :: Text -> Text
rawStringIfNeeded text =
  if needed
    then
      asText . textToRawRustString $ text
    else "\"" <> text <> "\""
 where
  needed = Text.any (\c -> c `elem` ("\\\"" :: [Char])) text

regexToRawRustString :: Regex -> RawRustString
regexToRawRustString = textToRawRustString . regexToText

textToRawRustString :: Text -> RawRustString
textToRawRustString text = RRS [i|r#{h}"#{text}"#{h}|]
 where
  h = Text.replicate hashes "#"
  (_, hashes) = Text.foldl (flip folder) (0, 0) text

  folder :: Char -> (Int, Int) -> (Int, Int)
  folder '\"' (n, m) = (n + 1, max (n + 1) m)
  folder _ (_, n) = (0, n)
