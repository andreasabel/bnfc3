module BNFC.Backend.Txt2Tags.State where

import BNFC.Interface.CompileOptions

import BNFC.Backend.Txt2Tags.Options

data Txt2TagsBackendState = Txt2TagsSt
  { globalOpt :: CompileOptions
  , txtOpts :: Txt2TagsBackendOptions
  }
