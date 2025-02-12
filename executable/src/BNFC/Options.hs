module BNFC.Options where

import BNFC.Interface.CompileOptions
import BNFC.Prelude
import Options.Applicative
import Options.Applicative.Help.Pretty qualified as P (pretty, vcat)
import System.Environment (getArgs)

import BNFC.Commands
import BNFC.Commands.Compile (compileOptionsParser)
import BNFC.Options.InfoOptions

-- programOptions :: Parser Command
-- programOptions = defGo <$> commandsParser

-- getOptInput :: Command -> FilePath
-- getOptInput = optInput . CompileOptions

getOptInputGo :: CompileOptions -> FilePath
getOptInputGo = optInput

-- * Option parsing and handling

options :: IO Command
options = options' =<< getArgs

options' :: [String] -> IO Command
options' args =
  execParser' args $
    info
      (helper <*> versionOption <*> numericVersionOption <*> licenseOption <*> commandsParser)
      (header "The BNF Converter" <> footerDoc (Just foot))
 where
  foot = P.vcat $ P.pretty <$> ["" :: String]

type Target = Maybe FilePath

-- * Patch to optparse-applicative

-- | Like 'execParser', but parse given argument list rather than those from 'getArgs'.
execParser' :: [String] -> ParserInfo a -> IO a
execParser' = customExecParser' defaultPrefs

-- | Run a program description with custom preferences.
customExecParser' :: ParserPrefs -> [String] -> ParserInfo a -> IO a
customExecParser' pprefs args pinfo =
  handleParseResult $ execParserPure pprefs pinfo args

isDryRun :: a -> Bool
isDryRun = const False
