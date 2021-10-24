{-# LANGUAGE OverloadedStrings #-}

module BNFC.Backend.Haskell.Makefile where

import BNFC.Backend.CommonInterface.Backend ( Result )

import BNFC.Backend.Common.Makefile
import BNFC.Backend.Common.Utils as Utils
import BNFC.Backend.Common.StringUtils

import BNFC.Backend.Haskell.Options
import BNFC.Backend.Haskell.State
import BNFC.Backend.Haskell.Utilities.Utils

import BNFC.CF

import BNFC.Options.GlobalOptions

import BNFC.Prelude

import Control.Monad.State

import qualified Data.Map     as Map
import           Data.List   (intersperse)
import           Data.String (fromString)

import System.FilePath (dropExtension, takeBaseName, (</>), (<.>))

import Prettyprinter
import Prettyprinter.Render.String

haskellmakefile :: LBNF -> State HaskellBackendState Result
haskellmakefile _ = do
  st <- get
  let
    hsOpts         = haskellOpts st
    force          = optForce $ globalOpt st
    cfName         = takeBaseName $ optInput $ globalOpt st
    pathToGrammar  = optInput $ globalOpt st
    outDir         = optOutDir $ globalOpt st
    inDirectory    = inDir hsOpts
  return [("Makefile", cf2makefile hsOpts force cfName inDirectory outDir pathToGrammar)]

cf2makefile :: HaskellBackendOptions -> Bool -> String -> Bool -> Maybe FilePath -> FilePath -> String
cf2makefile hsOpts force cfName inDir outDir pathToGrammar  =
  renderString . layoutSmart defaultLayoutOptions $
    makefileDoc hsOpts force cfName inDir outDir pathToGrammar

makefileDoc :: HaskellBackendOptions -> Bool -> String -> Bool -> Maybe FilePath -> FilePath -> Doc ()
makefileDoc hsOpts force cfName inDir outDir pathToGrammar  = vsep . intersperse emptyDoc $
  [ header
  , phonyRule
  , defaultRule
  , "# Rules for building the parser."
  ]
  ++
  Utils.when (isNothing outDir) [ bnfcRule ]
  ++
  [ happyRule
  , alexRule
  , testParserRule
  , "# Rules for cleaning generated files."
  , cleanRule
  , distClean
  , "# EOF"
  ]

  where

  header :: Doc ()
  header = vsep
    [ "# Makefile for building the parser and test program."
    , emptyDoc
    , "GHC        = ghc"
    , "GHC_OPTS   = -package prettyprinter -package prettyprinter-ansi-terminal"
    , "HAPPY      = happy"
    , "HAPPY_OPTS = --array --info --ghc --coerce"
    , "ALEX       = alex"
    , "ALEX_OPTS  = --ghc"
    ]

  phonyRule :: Doc ()
  phonyRule = vsep
    [ "# List of goals not corresponding to file names."
    , emptyDoc
    , mkRule ".PHONY" [ "all", "clean", "distclean" ] []
    ]

  defaultRule :: Doc ()
  defaultRule = vsep
    [ "# Default goal."
    , emptyDoc
    , mkRule "all" dependencies []
    ]
    where
      dependencies = [ mkDir inDir cfName "Test" ]

  bnfcRule :: Doc ()
  bnfcRule = mkRule target [ pathToGrammar ] recipe
    where
      target = unwords [ absSintax, lexerSpec, parserSpec, parserTest , printer ]

      recipe = "bnfc " ++ (if force then "-f " else "") ++
        pathToGrammar ++ " haskell" ++ printHaskellOptions hsOpts

  -- | Rule to invoke @happy@.
  happyRule :: Doc ()
  happyRule = mkRule "%.hs" [ "%.y" ] "${HAPPY} ${HAPPY_OPTS} $<"

  -- | Rule to invoke @alex@.
  alexRule :: Doc ()
  alexRule = mkRule "%.hs" [ "%.x" ] "${ALEX} ${ALEX_OPTS} $<"

  -- | Rule to build Haskell test parser.
  testParserRule :: Doc ()
  testParserRule = mkRule targets dependencies "${GHC} ${GHC_OPTS} $@"
    where
    targets :: String
    targets = mkDir inDir cfName "Test"
    dependencies :: [String]
    dependencies =
      [ absSintax
      , lexer
      , parserSpec
      , parser
      , printer
      , parserTest
      ]

  cleanRule :: Doc ()
  cleanRule = mkRule "clean" [] recipe
    where
      recipe = "-rm " ++ filesToClean

      filesToClean =
        if inDir
        then unwords $ executable : map ((fstCharUpper cfName </> "*") <>) genHs
        else unwords $ executable : map ("*" <>) genHs

      genHs  = [ ".hi", ".o" ]

  distClean :: Doc ()
  distClean = mkRule "distclean" ["clean"] recipe
    where
      recipe = "-rm " ++ unwords
        [ absSintax
        , lexerSpec
        , lexer
        , parserSpec
        , parser
        , parserTest
        , printer
        , template
        , absSintax <.> "bak"
        , lexerSpec <.> "bak"
        , lexer <.> "bak"
        , parserSpec <.> "bak"
        , parser <.> "bak"
        , parserTest <.> "bak"
        , printer <.> "bak"
        , template <.> "bak"
        , parserInfo
        , "Makefile"
        , "Makefile.bak"
        ]
        ++ if inDir then "\n\t" ++ "-rmdir " ++ fstCharUpper cfName else ""

  -- Paths to enerated components.
  absSintax  = mkFilePath inDir cfName "Abs" "hs"
  lexerSpec  = mkFilePath inDir cfName "Lex" "x"
  lexer      = mkFilePath inDir cfName "Lex" "hs"
  parserSpec = mkFilePath inDir cfName "Par" "y"
  parser     = mkFilePath inDir cfName "Par" "hs"
  parserInfo = mkFilePath inDir cfName "Par" "info"
  parserTest = mkFilePath inDir cfName "Test" "hs"
  printer    = mkFilePath inDir cfName "Print" "hs"
  template   = mkFilePath inDir cfName "Skel" "hs"

  executable = dropExtension parserTest
