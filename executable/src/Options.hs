module Options where

import BNFC.Prelude
import Options.Applicative

import Commands (Command, commandsParser)
import Options.InfoOptions (infoOpts)

-- * Option parsing and handling

parseOptions :: [String] -> IO Command
parseOptions args =
  execParser' args
    $ info
      (helper <*> infoOpts <*> commandsParser)
      (header "The BNF Converter")

-- * Patch to optparse-applicative

-- | Like 'execParser', but parse given argument list rather than those from 'getArgs'.
execParser' :: [String] -> ParserInfo a -> IO a
execParser' = customExecParser' defaultPrefs

-- | Run a program description with custom preferences.
customExecParser' :: ParserPrefs -> [String] -> ParserInfo a -> IO a
customExecParser' pprefs args pinfo =
  handleParseResult $ execParserPure pprefs pinfo args
