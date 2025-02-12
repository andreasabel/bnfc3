module BNFC.Backend.Txt2Tags.InitState where

import BNFC.Interface.Backend
import BNFC.Prelude

import BNFC.Backend.Txt2Tags.Options (Txt2TagsBackendOptions)
import BNFC.Backend.Txt2Tags.State

txt2tagsInitState
  :: (Backend b, Txt2TagsBackendOptions ~ BackendOptions b, Txt2TagsBackendState ~ BackendState b)
  => BackendEnv b
  -> Except String (BackendState b)
txt2tagsInitState env =
  let BackendEnv {envCompileOpts = globalOpts, envBackendOpts = txtOpts} = env
   in do
        return
          $ Txt2TagsSt
            globalOpts
            txtOpts
