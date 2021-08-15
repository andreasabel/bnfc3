module BNFC.Options.Target where

import BNFC.Prelude

----------------------------------------------------------------------------
-- what follows has been taken from bnfc 2.9

-- | Target languages
data TargetLanguage =
  TargetC | TargetCpp | TargetCppNoStl
  | TargetHaskell | TargetHaskellGadt | TargetLatex
  | TargetJava | TargetOCaml | TargetPygments
  | TargetCheck
  deriving (Eq, Bounded, Enum, Ord)

-- | List of Haskell target.
haskellTargets :: [TargetLanguage]
haskellTargets = [ TargetHaskell, TargetHaskellGadt ]

instance Show TargetLanguage where
  show TargetC            = "C"
  show TargetCpp          = "C++"
  show TargetCppNoStl     = "C++ (without STL)"
  show TargetHaskell      = "Haskell"
  show TargetHaskellGadt  = "Haskell (with GADT)"
  show TargetLatex        = "Latex"
  show TargetJava         = "Java"
  show TargetOCaml        = "OCaml"
  show TargetPygments     = "Pygments"
  show TargetCheck        = "Check LBNF file"
