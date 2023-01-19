-- | A class for pretty-printing.

module BNFC.Utils.Pretty ( module BNFC.Utils.Pretty, module Prettyprinter ) where

import Prelude
import Prettyprinter       hiding (cat)
import GHC.Exts            ( IsList(..) )
import qualified Data.Text as Text

import BNFC.Utils.List     ( interleave )
import BNFC.Utils.List1    ( String1 )

instance {-# OVERLAPPING #-} Pretty String1 where
  pretty = prettyString1

prettyString1 :: String1 -> Doc ann
prettyString1 = pretty . Text.pack . toList

-- | Separate by empty line and terminate final doc by a newline

paragraphs :: [Doc ann] -> Doc ann
paragraphs = vsep . (`interleave` repeat emptyDoc)

-- | Pretty-print in single quotes.

quote :: Pretty a => a -> Doc ann
quote = squotes . pretty
