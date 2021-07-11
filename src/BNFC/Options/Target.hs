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

-- | Which version of Alex is targeted?
data AlexVersion = Alex3
  deriving (Show,Eq,Ord,Bounded,Enum)

-- | Happy modes
data HappyMode = Standard | GLR
  deriving (Eq,Show,Bounded,Enum,Ord)

-- | Which parser generator for ocaml?
data OCamlParser = OCamlYacc | Menhir
    deriving (Eq,Show,Ord)

-- | Which Java backend?
data JavaLexerParser = JLexCup | JFlexCup | Antlr4
    deriving (Eq,Show,Ord)

data RecordPositions = RecordPositions | NoRecordPositions
    deriving (Eq,Show,Ord)

-- | How to represent token content in the Haskell backend?

data TokenText
  = StringToken      -- ^ Represent strings as @String@.
  | ByteStringToken  -- ^ Represent strings as @ByteString@.
  | TextToken        -- ^ Represent strings as @Data.Text@.
  deriving (Eq, Ord, Show)
