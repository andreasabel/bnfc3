-- | Global options parser.
module BNFC.Interface.CompileOptions (CompileOptions (..)) where

import BNFC.Prelude

-- | Global options.
data CompileOptions = CompileOptions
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
