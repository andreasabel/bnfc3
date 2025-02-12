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

{-
manifest =
  Manifest
    { name = "Check"
    , invokeBy = "check"
    , description = "Just check the input LBNF file. No output."
    , kind = [Other]
    }
-}

data Command
  = RunBackend BackendCommand
  | Check
  | ListBackends

data BackendCommand
  = CmdAgda (BackendOptions 'Agda)
  | CmdC (BackendOptions 'C)
  | CmdCpp (BackendOptions 'Cpp)
  | CmdHaskell (BackendOptions 'Haskell)
  | CmdLatex (BackendOptions 'Latex)
  | CmdJava (BackendOptions 'Java)
  | CmdOCaml (BackendOptions 'OCaml)
  | CmdTxt2Tags (BackendOptions 'Txt2Tags)
  | CmdRust (BackendOptions 'Rust)

-- | subcommands parser.
commandsParser :: Parser Command
commandsParser =
  hsubparser
    $ (genCommand @'Agda CmdAgda)
    <> (genCommand @'C CmdC)
    <> (genCommand @'Cpp CmdCpp)
    <> (genCommand @'Haskell CmdHaskell)
    <> (genCommand @'Java CmdJava)
    <> (genCommand @'Latex CmdLatex)
    <> (genCommand @'OCaml CmdOCaml)
    <> (genCommand @'Rust CmdRust)
    <> (genCommand @'Txt2Tags CmdTxt2Tags)

-- | Generates a @Mod CommandFields Command@ to be used with Applicative
genCommand
  :: forall b
   . Backend b
  => (BackendOptions b -> BackendCommand)
  -> Mod CommandFields Command
genCommand mc =
  command (invokeBy mani) (info (RunBackend <$> mc <$> parseOpts @b) (progDesc . description $ mani))
 where
  mani = manifest @b
