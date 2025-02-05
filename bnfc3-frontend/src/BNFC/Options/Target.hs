module BNFC.Options.Target where

import BNFC.Prelude

----------------------------------------------------------------------------

-- | Target languages
data TargetLanguage
  = TargetAgda
  | TargetC
  | TargetCpp
  | TargetHaskell
  | TargetLatex
  | TargetJava
  | TargetOCaml
  | TargetTxt2Tags
  | TargetCheck
  deriving (Bounded, Enum, Eq, Ord)

-- Note: Every target language *must* have an @instance Backend 'Lang@
