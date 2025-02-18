{-# LANGUAGE OverloadedStrings #-}

module BNFC.Backend.Txt2Tags.Makefile where

import BNFC.Interface
import BNFC.Prelude
import Prettyprinter.Render.String

import BNFC.Backend.Txt2Tags.Options
import BNFC.Backend.Txt2Tags.State

txt2tagsmakefile
  :: (Backend b, Txt2TagsBackendState ~ BackendState b)
  => BackendExec b FileOutputs
txt2tagsmakefile = do
  st <- get
  let cfName = takeBaseName $ optInput $ globalOpt st
      t = target $ txtOpts st
  return [FileContents ("Makefile") (pack $ makefileString cfName t)]

makefileString :: String -> String -> String
makefileString cfName target =
  renderString
    . layoutSmart defaultLayoutOptions
    $ makefileDoc cfName target

makefileDoc :: String -> String -> Doc ()
makefileDoc cfName t =
  vsep
    [ "TARGET=" <> target
    , emptyDoc
    , grammar
        <> dot
        <> "$(TARGET)"
        <> colon
        <+> grammar
        <> dot
        <> "t2t"
    , "\ttxt2tags -t" <+> "$(TARGET)" <+> grammar <> dot <> "t2t"
    , emptyDoc
    , ".PHONY: clean"
    , "clean:"
    , "\t-rm" <+> grammar <> dot <> "$(TARGET)"
    , emptyDoc
    , "cleanall : clean"
    , "\t-rm" <+> "Makefile" <+> grammar <> dot <> "t2t"
    ]
 where
  grammar = fromString cfName
  target = fromString t
