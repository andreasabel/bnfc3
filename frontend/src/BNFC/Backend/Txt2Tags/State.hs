module BNFC.Backend.Txt2Tags.State where

import BNFC.Backend.Txt2Tags.Options
import BNFC.Interface.GlobalOptions

data Txt2TagsBackendState = Txt2TagsSt
  { globalOpt :: GlobalOptions
  , txtOpts :: Txt2TagsBackendOptions
  }
