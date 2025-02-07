{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeFamilies #-}

module BNFC.Backend.Check where

import BNFC.Interface.Backend
import BNFC.Interface.Manifest
import BNFC.Interface.Rename
import BNFC.Prelude

import BNFC.Backends.Internal (Backends (Check))

instance Backend 'Check where
  type BackendOptions 'Check = ()
  type BackendState 'Check = ()
  manifest =
    Manifest
      { name = "Check"
      , invokeBy = "check"
      , description = "Just check the input LBNF file. No output."
      , kind = [Other]
      }
  renameLabel = Accept
  renameDefine = Accept
  renameCategory = Accept
  parseOpts = pure ()
  initState :: BackendEnv Check -> Except String (BackendState Check)
  initState = const $ return ()
  abstractSyntax = return []
  printer = return []
  lexer = return []
  parser = return []
  parserTest = return []
  makefile = return []
