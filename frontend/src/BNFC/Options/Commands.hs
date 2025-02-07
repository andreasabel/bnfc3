{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TemplateHaskell #-}

-- | Commands Subparsers.
module BNFC.Options.Commands where

import BNFC.Backends
import BNFC.Interface.Backend
import BNFC.Interface.Manifest
import BNFC.Prelude
import Options.Applicative

import BNFC.Template

{-
Generating
data Command
  = CTargetAgda (BackendOptions 'TargetAgda)
  | CTargetC (BackendOptions 'TargetC)
  ...
-}
$(createCommands "Command" ''BackendOptions ''Backends)

-- | subcommands parser.
commandsParser :: Parser Command
commandsParser =
  hsubparser $(generateCommands 'genCommand '(<>) ''Backends)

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
