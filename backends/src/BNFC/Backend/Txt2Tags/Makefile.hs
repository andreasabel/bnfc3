{-# LANGUAGE OverloadedStrings #-}

module BNFC.Backend.Txt2Tags.Makefile where

import BNFC.Interface
import BNFC.Prelude
import Prettyprinter.Render.String

import BNFC.Backend.Txt2Tags.Options

txt2tagsmakefile
  :: (Backend b, Txt2TagsBackendOptions ~ BackendOptions b)
  => BackendExec b FileOutputs
txt2tagsmakefile = do
  co <- asks envCompileOpts
  t <- asks envBackendOpts <&> target
  let cfName = takeBaseName . optInput $ co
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
