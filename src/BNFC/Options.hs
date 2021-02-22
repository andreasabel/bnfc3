{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE RecordWildCards #-}

module BNFC.Options where

import BNFC.Prelude

import qualified Data.List as List

import Options.Applicative
import Options.Applicative.Help.Pretty (vcat, text) -- , (<$$>))

import System.Directory   (doesFileExist, doesDirectoryExist, createDirectoryIfMissing)
import System.Environment (getArgs)
import System.Exit        (exitFailure)
import System.FilePath
  (splitExtension, addExtension, takeFileName, takeDirectory, hasTrailingPathSeparator, (</>))
import System.IO          (hPutStr, stderr)

import BNFC.License
import BNFC.Version

self :: String
self = "bnfc"

-- * Option parsing and handling

data Options = Options
  { optVerbose    :: Bool
  , optDryRun     :: Bool
  , optForce      :: Bool
  , optOutDir     :: Maybe FilePath
  , optInput      :: FilePath
  } deriving Show

options :: IO Options
options = options' =<< getArgs

options' :: [String] -> IO Options
options' args =
  execParser' args $
    info (helper <*> versionOption <*> numericVersionOption <*> licenseOption <*> programOptions)
         (header "The BNF Converter"
          <> footerDoc (Just foot))

  where
  versionOption =
    infoOption (unwords versionWords)
      $  long "version"
      <> help "Show version info."
  versionWords = [ self, "version", version ]

  numericVersionOption =
    infoOption version
      $  long "numeric-version"
      <> help "Show just version number."
      -- Newline at the end:
      -- <> helpDoc (Just $ text "Show just version number." <$$> text "")

  licenseOption =
    infoOption license
      $  long "license"
      <> help (unwords ["Show", self, "license text."])

  programOptions = Options
    <$> oVerbose
    <*> oDryRun
    <*> oForce
    <*> oOutDir
    <*> oInput

  oForce =
    switch
      $  long "force"
      <> short 'f'
      <> help "Continue in spite of errors."

  oDryRun =
    switch
      $  long "dry-run"
      <> help "Do not write any output files, just explain what would happen."

  oVerbose =
    switch
      $  long "verbose"
      <> short 'v'
      <> help "Comment on what is happening."

  oOutDir =
    optional $ strOption
      $  long "outdir"
      <> short 'o'
      <> metavar "OUTDIR"
      <> action "directory"
      <> help "Name of output directory."

  oInput :: Parser FilePath
  oInput =
    strArgument
      $  metavar "GRAMMARFILE"
      <> action "file"
      <> help "The LBNF grammar file."

  foot = vcat $ map text $ concat
    [ [ ""
      ]
    ]

type Target = Maybe FilePath

vocalizeOptions :: Options -> Target -> String
vocalizeOptions Options{..} target = unlines $ map concat
  [ [ "Plan:" ]
  , [ "- Read from "
    , "file " ++ optInput
    , "."
    ]
  ]

-- * Patch to optparse-applicative

-- | Like 'execParser', but parse given argument list rather than those from 'getArgs'.
execParser' :: [String] -> ParserInfo a -> IO a
execParser' = customExecParser' defaultPrefs

-- | Run a program description with custom preferences.
customExecParser' :: ParserPrefs -> [String] -> ParserInfo a -> IO a
customExecParser' pprefs args pinfo =
  handleParseResult $ execParserPure pprefs pinfo args
