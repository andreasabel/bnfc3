{-# LANGUAGE QuasiQuotes #-}

module BNFC.Backend.Rust.Utilities.Text where

import BNFC.Prelude
import Data.String.Interpolate (i)
import Data.Text qualified as Text

newtype RawRustString = RRS {raw :: Text}

instance Show RawRustString where
  show = show . raw

textToRawRustString :: Text -> RawRustString
textToRawRustString text = RRS [i|r#{h}"#{text}"#{h}|]
 where
  h = Text.replicate hashes "#"
  (_, hashes) = Text.foldl (flip folder) (0, 0) text

  folder :: Char -> (Int, Int) -> (Int, Int)
  folder '\"' (_, n) = (0, n)
  folder _ (n, m) = (n + 1, max (n + 1) m)
