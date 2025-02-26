{-# LANGUAGE QuasiQuotes #-}

module BNFC.Backend.Rust.Utilities.Text where

import BNFC.Prelude
import BNFC.Types.Regex
import BNFC.Utils.Text qualified as T
import Data.String.Interpolate (i)
import Data.Text qualified as T

import BNFC.Backend.Rust.Utilities.Regex

-- | Removes an optional @r#@ prefix from a string.
unescape :: Text -> Text
unescape t = if "r#" `T.isPrefixOf` t then T.drop 2 t else t

newtype RawRustString = RRS {raw :: Text} deriving (Eq, Ord)

instance AsText RawRustString where
  asText = raw

instance Show RawRustString where
  show = T.unpack . raw

rawStringIfNeeded :: Text -> Text
rawStringIfNeeded text =
  if needed
    then
      asText . textToRawRustString $ text
    else T.concat ["\"", text, "\""]
 where
  needed = T.any (\c -> c `elem` ("\\\"" :: [Char])) text

regexToRawRustString :: Regex -> RawRustString
regexToRawRustString = textToRawRustString . regexToText

textToRawRustString :: Text -> RawRustString
textToRawRustString text = RRS [i|r#{h}"#{text}"#{h}|]
 where
  h = T.replicate hashes "#"
  (_, hashes) = T.foldl (flip folder) (0, 0) text

  folder :: Char -> (Int, Int) -> (Int, Int)
  folder '\"' (n, m) = (n + 1, max (n + 1) m)
  folder _ (_, n) = (0, n)

indent :: Text -> Text
indent = indentN 1

indentN :: Int -> Text -> Text
indentN n = T.spacelN (n * 4)
