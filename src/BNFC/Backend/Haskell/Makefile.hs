{-# LANGUAGE OverloadedStrings #-}

module BNFC.Backend.Haskell.Makefile where

import BNFC.Backend.CommonInterface.Backend ( Result )

import BNFC.Backend.Common.Makefile
import BNFC.Backend.Common.Utils as Utils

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

import System.FilePath (takeBaseName, (</>), (<.>))

import Prettyprinter
import Prettyprinter.Render.String

haskellmakefile :: LBNF -> State HaskellBackendState Result
haskellmakefile lbnf = do
  st <- get
  let
    cfName         = takeBaseName $ optInput $ globalOpt st
    pathToGrammar  = optInput $ globalOpt st
    outDir         = optOutDir $ globalOpt st
    inDirectory    = inDir $ haskellOpts st
  return [("Makefile", cf2makefile lbnf cfName inDirectory outDir pathToGrammar)]

cf2makefile :: LBNF -> String -> Bool -> Maybe FilePath -> FilePath -> String
cf2makefile lbnf cfName inDir outDir pathToGrammar  =
  renderString . layoutSmart defaultLayoutOptions $
    makefileDoc lbnf cfName inDir outDir pathToGrammar

makefileDoc :: LBNF -> String -> Bool -> Maybe FilePath -> FilePath -> Doc ()
makefileDoc lbnf cfName inDir outDir pathToGrammar  = vsep . intersperse emptyDoc $
  [ header
  , phonyRule
  , defaultRule
  , "# Rules for building the parser."
  ]
  ++
  Utils.when (isJust outDir) [ bnfcRule ]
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
    , "HAPPY      = happy"
    , "HAPPY_OPTS = --array --info --ghc --coerce"
    , "ALEX       = alex"
    , "ALEX_OPTS  = --ghc"
    ]

  phonyRule :: Doc ()
  phonyRule = vsep
    [ "# List of goals not corresponding to file names."
    , ""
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

      recipe = "$(BNFC) " ++ pathToGrammar ++ " haskell -d"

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
      , lexerSpec
      , parserSpec
      , parserTest
      , printer
      ]

  cleanRule :: Doc ()
  cleanRule = mkRule "clean" [] recipe
    where
      recipe = "-rm " ++ filesToClean

      filesToClean =
        if inDir
        then unwords $ map ((cfName </> "*") <.>) (genHs ++ genLtx)
        else unwords $ map ("*" ++) (genHs ++ genLtx)

      genHs  = [ "*.hi", "*.o" ]
      genLtx = [ "*.log", "*.aux", "*.dvi" ]

  distClean :: Doc ()
  distClean = mkRule "distclean" ["clean"] recipe
    where
      recipe = "-rm " ++ unwords
        [ absSintax
        , lexerSpec
        , parserSpec
        , parserTest
        , printer
        , absSintax <.> "bak"
        , lexerSpec <.> "bak"
        , parserSpec <.> "bak"
        , parserTest <.> "bak"
        , printer <.> "bak"
        ]

  -- Paths to enerated components.
  absSintax  = mkFilePath inDir cfName "Abs" "hs"
  lexerSpec  = mkFilePath inDir cfName "Lex" "x"
  parserSpec = mkFilePath inDir cfName "Par" "y"
  parserTest = mkFilePath inDir cfName "Test" "hs"
  printer    = mkFilePath inDir cfName "Print" "hs"
