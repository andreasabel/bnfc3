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
        "The definition" <+> quote f <+> "was renamed to" <+> quote t <> dot
      LabelRename f t ->
        "The label" <+> quote f <+> "was renamed to" <+> quote t <> dot
      CategoryRename f t ->
        "The category" <+> quote f <+> "was renamed to" <+> quote t <> dot
