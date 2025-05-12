{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TypeFamilies #-}

module BNFC.Backend.C where

import BNFC.Interface
import BNFC.Prelude
import Options.Applicative

import BNFC.Backends.Internal (Backends (C))

instance Backend 'C where
  type BackendOptions 'C = CBackendOptions

  manifest =
    Manifest
      { name = "C"
      , commandName = "c"
      , description = "Output C code (not implemented)"
      , kind = [Parser, Lexer]
      }

  parseOpts :: Parser CBackendOptions
  parseOpts = cOptionsParser

newtype CBackendOptions = COpts Bool

cOptionsParser :: Parser CBackendOptions
cOptionsParser = COpts <$> oLineNumbers
 where
  -- line-numbers option
  oLineNumbers =
    switch
      ( short 'l'
          <> long "line-numbers"
          <> help "Add and set line_number field for all syntax classes"
      )
