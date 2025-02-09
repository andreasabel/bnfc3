-- | Global options parser.
module BNFC.Interface.GlobalOptions where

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
