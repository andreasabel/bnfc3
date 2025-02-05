module BNFC.Options where

import Options.Applicative
import Options.Applicative.Help.Pretty qualified as P (pretty, vcat)
import System.Environment (getArgs)

import BNFC.Options.Commands
import BNFC.Options.GlobalOptions
import BNFC.Options.InfoOptions
import BNFC.Prelude

data Options = Options
  { globalOptions :: GlobalOptions
  , command :: Command
  }

programOptions :: Parser Options
programOptions = Options <$> globalOptionsParser <*> commandsParser

getOptInput :: Options -> FilePath
getOptInput = optInput . globalOptions

getOptInputGo :: GlobalOptions -> FilePath
getOptInputGo = optInput

-- * Option parsing and handling

options :: IO Options
options = options' =<< getArgs

options' :: [String] -> IO Options
options' args =
  execParser' args $
    info
      (helper <*> versionOption <*> numericVersionOption <*> licenseOption <*> programOptions)
      ( header "The BNF Converter"
          <> footerDoc (Just foot)
      )
 where
  foot =
    P.vcat $
      map P.pretty $
        concat
          [
            [ "" :: String
            ]
          ]

type Target = Maybe FilePath

-- * Patch to optparse-applicative

-- | Like 'execParser', but parse given argument list rather than those from 'getArgs'.
execParser' :: [String] -> ParserInfo a -> IO a
execParser' = customExecParser' defaultPrefs

-- | Run a program description with custom preferences.
customExecParser' :: ParserPrefs -> [String] -> ParserInfo a -> IO a
customExecParser' pprefs args pinfo =
  handleParseResult $ execParserPure pprefs pinfo args

isDryRun :: Options -> Bool
isDryRun = optDryRun . globalOptions
