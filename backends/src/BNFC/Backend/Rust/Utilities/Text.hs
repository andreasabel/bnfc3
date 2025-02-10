{-# LANGUAGE OverloadedStrings #-}

module BNFC.Backend.Rust.Utilities.Text where

import BNFC.Prelude
import Data.String.Interpolate (i)

newtype RawRustString = RRS {raw :: Text}

instance Show RustRawString where
  show = raw

textToRawRustString :: Text -> RawRustString
textToRawRustString text = [i|r#{hashes}"#{text}"#{hashes}|]
 where
  (_, hashes) = foldl folder (0, 0) text
  folder "\"" (_, n) = (0, n)
  folder _ (n, m) = (n + 1, max (n + 1) m)