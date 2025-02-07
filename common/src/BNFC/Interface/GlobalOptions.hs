-- | Global options parser.
module BNFC.Interface.GlobalOptions where

import Options.Applicative

import BNFC.Prelude

-- | Global options.
data GlobalOptions = GlobalOptions
  { optVerbose :: Bool
  , optCheckOnly :: Bool
  , optDryRun :: Bool
  , optForce :: Bool
  , optOutDir :: Maybe FilePath
  , optMakeFile :: Bool
  , optNoBackendCheck :: Bool
  , optInput :: FilePath
  }
  deriving Show

-- | Global options parser.
globalOptionsParser :: Parser GlobalOptions
globalOptionsParser =
  GlobalOptions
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
