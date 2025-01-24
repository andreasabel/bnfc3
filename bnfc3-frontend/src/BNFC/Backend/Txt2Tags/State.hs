module BNFC.Backend.Txt2Tags.State where

import BNFC.Options.GlobalOptions

import BNFC.Backend.Txt2Tags.Options

data Txt2TagsBackendState = Txt2TagsSt
  { globalOpt :: GlobalOptions
  , txtOpts :: Txt2TagsBackendOptions
  }
