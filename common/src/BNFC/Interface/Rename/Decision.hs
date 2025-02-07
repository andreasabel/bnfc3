module BNFC.Interface.Rename.Decision where

import BNFC.Prelude

-- | The decision to accept or reject a label, definition, or category,
-- and possibly change it
data Decision
  = -- | The text should remain unchanged
    Unchanged
  | -- | The text should be rejected
    Rejected
  | -- | The text should be changed to the new text
    Changed Text1
  deriving (Eq, Show)
