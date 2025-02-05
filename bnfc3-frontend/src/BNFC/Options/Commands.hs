{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}

-- | Commands Subparsers.
module BNFC.Options.Commands where

import Options.Applicative

import BNFC.Backend.Agda ()
import BNFC.Backend.C ()
import BNFC.Backend.CPP ()
import BNFC.Backend.Haskell ()
import BNFC.Backend.Java ()
import BNFC.Backend.Latex ()
import BNFC.Backend.OCaml ()
import BNFC.Backend.Txt2Tags ()
import BNFC.Interface.Backend
import BNFC.Interface.Manifest
import BNFC.Options.CheckBackend ()
import BNFC.Options.Target
import BNFC.Prelude

-- | subcommands parser.
commandsParser :: Parser Command
commandsParser =
  hsubparser
    $ (genCommand @'TargetC C)
    <> (genCommand @'TargetCpp Cpp)
    <> (genCommand @'TargetHaskell Haskell)
    <> (genCommand @'TargetAgda Agda)
    <> (genCommand @'TargetJava Java)
    <> (genCommand @'TargetLatex Latex)
    <> (genCommand @'TargetOCaml OCaml)
    <> (genCommand @'TargetTxt2Tags Txt2Tags)
    <> (genCommand @'TargetCheck Check)

data Command
  = Agda (BackendOptions 'TargetAgda)
  | C (BackendOptions 'TargetC)
  | Cpp (BackendOptions 'TargetCpp)
  | Haskell (BackendOptions 'TargetHaskell)
  | Java (BackendOptions 'TargetJava)
  | Latex (BackendOptions 'TargetLatex)
  | OCaml (BackendOptions 'TargetOCaml)
  | Txt2Tags (BackendOptions 'TargetTxt2Tags)
  | Check (BackendOptions 'TargetCheck)

-- | Generates a @Mod CommandFields Command@ to be used with Applicative
genCommand
  :: forall b
   . Backend b
  => (BackendOptions b -> Command)
  -> Mod CommandFields Command
genCommand mc = command (invokeBy mani) (info (mc <$> parseOpts @b) (progDesc . description $ mani))
 where
  mani = manifest @b
