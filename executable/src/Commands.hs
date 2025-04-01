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

-- | The command invocations, with arguments, to BNFC
data Command
  = Compile CompileOptions BackendCommand
  | Check CheckCmdOptions
  | List ListOptions

-- | The result of a command invocation (excluding logs)
data CommandResult
  = CompileResult CompileResult
  | CheckCmdResult CheckCmdResult
  | ListResult ListResult

-- | Parser for backend commands

-- Impl note: Add new backends here to add them to the BNFC compile command.
-- Keep in alphabetical order!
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

-- | Parser for other (non-backend) commands
otherParser :: Parser Command
otherParser =
  hsubparser
    $ ( command
          "check"
          (info (Check <$> parseCheckOptions) (progDesc "Performs a general check on the LBNF file"))
      )
    <> ( command
           "list"
           (info (List <$> parseListOptions) (progDesc "Lists all backends and associated information"))
       )

-- | Parser for all subcommands.
commandsParser :: Parser Command
commandsParser =
  otherParser <|> backendParser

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

-- | Combines two parsers into a parser that parses them both
combineParsers :: Parser a -> Parser b -> Parser (a, b)
combineParsers = liftA2 (,)
