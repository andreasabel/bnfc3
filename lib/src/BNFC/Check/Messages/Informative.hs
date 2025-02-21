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
      DefineRename f t ->
        "The backend renamed the definition" <+> quote f <+> "to" <+> quote t
      LabelRename f t ->
        "The backend renamed the label" <+> quote f <+> "to" <+> quote t
      CategoryRename f t ->
        "The backend renamed the category" <+> quote f <+> "to" <+> quote t
