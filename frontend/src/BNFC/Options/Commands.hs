{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TemplateHaskell #-}

-- | Commands Subparsers.
module BNFC.Options.Commands where

import Options.Applicative

import BNFC.Interface.Backend
import BNFC.Interface.Manifest
import BNFC.Options.Instances
import BNFC.Options.Target
import BNFC.Prelude
import BNFC.Template

{-
Generating
data Command
  = CTargetAgda (BackendOptions 'TargetAgda)
  | CTargetC (BackendOptions 'TargetC)
  ...
-}
$(createCommands "Command" ''BackendOptions ''TargetLanguage)

-- | subcommands parser.
commandsParser :: Parser Command
commandsParser =
  hsubparser $(generateCommands 'genCommand '(<>) ''TargetLanguage)

{-
Generates:
 (genCommand @'TargetC C)
<> (genCommand @'TargetCpp Cpp)
<> (genCommand @'TargetHaskell Haskell)
<> (genCommand @'TargetAgda Agda)
<> (genCommand @'TargetJava Java)
<> (genCommand @'TargetLatex Latex)
<> (genCommand @'TargetOCaml OCaml)
<> (genCommand @'TargetTxt2Tags Txt2Tags)
<> (genCommand @'TargetCheck Check)
-}

-- | Generates a @Mod CommandFields Command@ to be used with Applicative
genCommand
  :: forall b
   . Backend b
  => (BackendOptions b -> Command)
  -> Mod CommandFields Command
genCommand mc = command (invokeBy mani) (info (mc <$> parseOpts @b) (progDesc . description $ mani))
 where
  mani = manifest @b
