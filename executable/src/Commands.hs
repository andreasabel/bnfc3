{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TemplateHaskell #-}

-- | Commands Subparsers.
module Commands where

import BNFC.Backends
import BNFC.Interface
import BNFC.Prelude
import Options.Applicative

import Commands.Check
import Commands.Compile
import Commands.List

data Command
  = Compile CompileOptions BackendCommand
  | Check CheckOptions
  | List ListOptions

data CommandResult
  = CompileResult CompileResult
  | CheckCmdResult CheckCmdResult
  | ListResult ListResult

backendParser :: Parser Command
backendParser =
  hsubparser
    $ commandGroup "Available backends:"
    <> (genCommand @'Agda CmdAgda)
    <> (genCommand @'C CmdC)
    <> (genCommand @'Cpp CmdCpp)
    <> (genCommand @'Haskell CmdHaskell)
    <> (genCommand @'Java CmdJava)
    <> (genCommand @'Latex CmdLatex)
    <> (genCommand @'OCaml CmdOCaml)
    <> (genCommand @'Rust CmdRust)
    <> (genCommand @'Txt2Tags CmdTxt2Tags)
    <> metavar "BACKEND"

-- | subcommands parser.
commandsParser :: Parser Command
commandsParser =
  hsubparser
    ( ( command
          "check"
          (info (Check <$> parseCheckOptions) (progDesc "Performs a general check on the LBNF file"))
      )
        <> ( command
               "list"
               (info (List <$> parseListOptions) (progDesc "Lists all backends and associated information"))
           )
    )
    <|> backendParser

-- | Generates a @Mod CommandFields Command@ to be used with Applicative
genCommand
  :: forall b
   . Backend b
  => (BackendOptions b -> BackendCommand)
  -> Mod CommandFields Command
genCommand mc =
  command
    (unpack . commandName $ mani)
    ( info
        (uncurry Compile <$> combineParsers compileOptionsParser (mc <$> parseOpts @b))
        (progDesc . unpack . description $ mani)
    )
 where
  mani = manifest @b

combineParsers :: Parser a -> Parser b -> Parser (a, b)
combineParsers = liftA2 (,)

-- Parser a -> Parser b -> Parser (a, b)
-- Parser BackendOptions, Parser CompileOptions
