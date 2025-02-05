module BNFC.Interface.Rename.Transform where

import BNFC.Prelude

-- | Transformation of labels, categories, or definitions.
data Transform
  = -- | Prepends some text to the name
    Prepending Text
  | -- | Appends some text to the name
    Appending Text

transform :: Transform -> Text1 -> Text1
transform (Prepending t1) t2 = t1 ?++ t2
transform (Appending t2) t1 = t1 ++? t2
