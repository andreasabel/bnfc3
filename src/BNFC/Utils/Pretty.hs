-- | A class for pretty-printing.

module BNFC.Utils.Pretty where

import Prelude
import Prettyprinter

import BNFC.Utils.List (interleave)

class Pretty a where
  pretty :: a -> Doc ()

-- | Separate by empty line and terminate final doc by a newline

paragraphs :: [Doc ann] -> Doc ann
paragraphs = vsep . (`interleave` repeat emptyDoc)
