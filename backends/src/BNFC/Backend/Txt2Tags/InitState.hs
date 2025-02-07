module BNFC.Backend.Txt2Tags.InitState where

import BNFC.Interface.GlobalOptions
import BNFC.Prelude

import BNFC.Backend.Txt2Tags.Options
import BNFC.Backend.Txt2Tags.State

txt2tagsInitState :: GlobalOptions -> Txt2TagsBackendOptions -> Except String Txt2TagsBackendState
txt2tagsInitState globalOpts txtOpts = do
  return
    $ Txt2TagsSt
      globalOpts
      txtOpts
