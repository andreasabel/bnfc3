module BNFC.Backend.Rust.Options where

import BNFC.Prelude
import Options.Applicative

data RustBackendOptions = RustOpts
  { parserCrateName :: Maybe Text
  , testParserCrateName :: Maybe Text
  }

rustOptionsParser :: Parser RustBackendOptions
rustOptionsParser = RustOpts <$> oParserCrateName <*> oTestParserCrateName
 where
  oParserCrateName =
    optional
      $ strOption (long "crate" <> help "Create the parser in a crate named CRATE" <> metavar "CRATE")
  oTestParserCrateName =
    optional
      $ strOption
        ( long "test-crate"
            <> help "Create the test parser in a crate named TEST-CRATE"
            <> metavar "TEST-CRATE"
        )
