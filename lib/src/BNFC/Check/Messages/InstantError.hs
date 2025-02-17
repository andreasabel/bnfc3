-- | Errors that instantly terminates LBNF checking
module BNFC.Check.Messages.InstantError (InstantError (..), PInstantError) where

import BNFC.CF
import BNFC.Prelude
import BNFC.Types.Position

-- | Instant error with optional position information
type PInstantError = WithPosition' InstantError

-- | Instant errors (check cannot continue).
data InstantError
  = --- Type checking expressions

    -- | Backend failed to initialize
    BackendInitFailed String
  | -- | The given label isn't contained in the 'Signature'.
    UndefinedLabel LabelName
  | -- | A list expression was found at the given type, which isn't a 'ListType'.
    ListsDontInhabitType Type
  deriving Show

instance Pretty InstantError where
  pretty =
    ("Fatal error:" <+>) . \case
      UndefinedLabel l ->
        "Undefined rule label" <+> quote l <> dot
      ListsDontInhabitType t ->
        "Cannot use list expressions at type" <+> quote t <> dot
      BackendInitFailed err ->
        "Initialization of backend failed:" <+> quote err <> dot
