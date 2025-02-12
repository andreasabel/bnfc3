module BNFC.Commands.Compile.Options where

import System.Exit (die, exitFailure)

import BNFC.Abs (Grammar)
import BNFC.Backends
import BNFC.Check.Run
import BNFC.Interface.Backend
import BNFC.Interface.CompileOptions (CompileOptions (..))
import BNFC.Par (myLexer, pGrammar)
import BNFC.Prelude
import BNFC.Write
import Options.Applicative
import System.Directory (getCurrentDirectory)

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

-- | Global options parser.
compileOptionsParser :: Parser CompileOptions
compileOptionsParser =
  CompileOptions
    <$> oVerbose
    <*> oCheckOnly
    <*> oDryRun
    <*> oForce
    <*> oOutDir
    <*> oMakeFile
    <*> oNoBackendCheck
    <*> oInput
 where
  oForce =
    switch $
      long "force"
        <> short 'f'
        <> help "Continue in spite of errors."

  oCheckOnly =
    switch $
      long "check-only"
        <> short 'c'
        <> help
          "Stop after check phase (which may include backend-compatibility check), without executing the backend phase"

  oDryRun =
    switch $
      long "dry-run"
        <> help "Do not write any output files, just explain what would happen."

  oVerbose =
    switch $
      long "verbose"
        <> short 'v'
        <> help "Comment on what is happening."

  oOutDir =
    optional $
      strOption $
        long "outdir"
          <> short 'o'
          <> metavar "OUTDIR"
          <> action "directory"
          <> help "Name of output directory."

  oMakeFile =
    switch $
      long "makefile"
        <> short 'm'
        <> help "Generate Makefile"

  oNoBackendCheck =
    switch $
      long "no-backend-check"
        <> help "Disable backend-compatibility check"

  oInput :: Parser FilePath
  oInput =
    strArgument $
      metavar "GRAMMARFILE"
        <> action "file"
        <> help "The LBNF grammar file."