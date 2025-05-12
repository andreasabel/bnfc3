module BNFC.Interface.Rename.Transform where

import BNFC.Interface.Rename.Constituents
import BNFC.Prelude
import BNFC.Utils.Text1 qualified as T1

-- | Transformation of labels, categories, or definitions.
data Transform
  = -- | Prepends some text to the name
    Prepending Text
  | -- | Appends some text to the name
    Appending Text
  | -- | Formats the label, category or definition according to the given data
    NamingConvention NamingConventionData
  | -- | Replaces one substring with another
    Replacing Text1 Text1
  | -- | Does nothing
    Nop
  deriving (Eq, Show)

transform :: Transform -> Text1 -> Text1
transform (Prepending t1) t2 = t1 ?++ t2
transform (Appending t2) t1 = t1 ++? t2
transform (NamingConvention ncd) t = formatIdentifierRules ncd t
transform (Replacing a b) t = T1.replace a b t
transform Nop t = t

replacing :: Text -> Text -> Transform
replacing a b = case (fromText a, fromText b) of
  (Just a', Just b') -> Replacing a' b'
  _ -> Nop

-- | Formats the text according to the given standard naming convention. See @NamingConvention@
formatAs :: NamingConvention -> Transform
formatAs = formatCustom . namingConventionData

-- | Formats the text according to the given custom naming convention. See @NamingConventionData@
formatCustom :: NamingConventionData -> Transform
formatCustom = NamingConvention

instance Pretty Transform where
  pretty Nop = "doing nothing"
  pretty (Replacing a b) = "replacing" <+> quote a <+> "by" <+> quote b
  pretty (Prepending t) = "prepending" <+> quote t
  pretty (Appending t) = "appending" <+> quote t
  pretty (NamingConvention ncd) = maybe "converting to a custom casing convention" pretty standardConvention
   where
    standardConventions :: [(NamingConventionData, Text)]
    standardConventions =
      map
        (mapFst $ prefix . namingConventionData)
        [ (SnakeCase, "snake_case")
        , (ScreamingSnakeCase, "SCREAMING_SNAKE_CASE")
        , (CamelCase, "camelCase")
        , (StrictCamelCase, "camelCase (strict)")
        , (PascalCase, "PascalCase")
        , (StrictPascalCase, "PascalCase (strict)")
        , (KebabCase, "kebab-case")
        , (ScreamingKebabCase, "SCREAMING-KEBAB-CASE")
        ]
    standardConvention :: Maybe Text
    standardConvention = lookup (prefix ncd) standardConventions

    prefix :: NamingConventionData -> NamingConventionData
    prefix nc = nc {constituentFormat = neTake 4 $ constituentFormat nc}
    neTake n (x :| xs) = x :| take n xs
