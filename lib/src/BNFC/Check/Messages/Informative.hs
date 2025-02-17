module BNFC.Check.Messages.Informative (Informative (..), PInformative) where

import BNFC.Prelude
import BNFC.Types.Position

-- | Informative messages with optional position information
type PInformative = WithPosition' Informative

data Informative
  = LabelRename Text1 Text1
  | CategoryRename Text1 Text1
  | DefineRename Text1 Text1
  deriving Show

instance Pretty Informative where
  pretty =
    ("Note:" <+>) . \case
      DefineRename from to ->
        "The backend renamed the definition" <+> quote from <+> "to" <+> quote to
      LabelRename from to ->
        "The backend renamed the label" <+> quote from <+> "to" <+> quote to
      CategoryRename from to ->
        "The backend renamed the category" <+> quote from <+> "to" <+> quote to
