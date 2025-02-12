module BNFC.Interface.Rename.Transform where

import BNFC.Interface.Rename.Constituents
import BNFC.Prelude

-- | Transformation of labels, categories, or definitions.
data Transform
  = -- | Prepends some text to the name
    Prepending Text
  | -- | Appends some text to the name
    Appending Text
  | -- | Formats the label, category or definition according to the given data
    NamingConvention NamingConventionData
  deriving (Eq, Show)

transform :: Transform -> Text1 -> Text1
transform (Prepending t1) t2 = t1 ?++ t2
transform (Appending t2) t1 = t1 ++? t2
transform (NamingConvention ncd) t = formatIdentifierRules ncd t

-- | Formats the text according to the given standard naming convention. See @NamingConvention@
formatAs :: NamingConvention -> Transform
formatAs = formatCustom . namingConventionData

-- | Formats the text according to the given custom naming convention. See @NamingConventionData@
formatCustom :: NamingConventionData -> Transform
formatCustom = NamingConvention
