module BNFC.Options where

import BNFC.Prelude

import qualified Data.List as List

import Options.Applicative
import Options.Applicative.Help.Pretty (vcat, text) -- , (<$$>))

import System.Directory   (doesFileExist, doesDirectoryExist, createDirectoryIfMissing)
import System.Environment (getArgs)
import System.Exit        (exitFailure)
import System.FilePath
  (splitExtension, addExtension, takeFileName, takeDirectory, hasTrailingPathSeparator, (</>))
import System.IO          (hPutStr, stderr)

import BNFC.License
import BNFC.Version

self :: String
self = "bnfc"

-- * Option parsing and handling

data Options = Options
  { optVerbose    :: Bool
  , optDryRun     :: Bool
  , optForce      :: Bool
  , optOutDir     :: Maybe FilePath
  , optInput      :: FilePath
  } deriving Show

options :: IO Options
options = options' =<< getArgs

options' :: [String] -> IO Options
options' args =
  execParser' args $
    info (helper <*> versionOption <*> numericVersionOption <*> licenseOption <*> programOptions)
         (header "The BNF Converter"
          <> footerDoc (Just foot))

  where
  versionOption =
    infoOption (unwords versionWords)
      $  long "version"
      <> help "Show version info."
  versionWords = [ self, "version", version ]

  numericVersionOption =
    infoOption version
      $  long "numeric-version"
      <> help "Show just version number."
      -- Newline at the end:
      -- <> helpDoc (Just $ text "Show just version number." <$$> text "")

  licenseOption =
    infoOption license
      $  long "license"
      <> help (unwords ["Show", self, "license text."])

  programOptions = Options
    <$> oVerbose
    <*> oDryRun
    <*> oForce
    <*> oOutDir
    <*> oInput

  oForce =
    switch
      $  long "force"
      <> short 'f'
      <> help "Continue in spite of errors."

  oDryRun =
    switch
      $  long "dry-run"
      <> help "Do not write any output files, just explain what would happen."

  oVerbose =
    switch
      $  long "verbose"
      <> short 'v'
      <> help "Comment on what is happening."

  oOutDir =
    optional $ strOption
      $  long "outdir"
      <> short 'o'
      <> metavar "OUTDIR"
      <> action "directory"
      <> help "Name of output directory."

  oInput :: Parser FilePath
  oInput =
    strArgument
      $  metavar "GRAMMARFILE"
      <> action "file"
      <> help "The LBNF grammar file."

  foot = vcat $ map text $ concat
    [ [ ""
      ]
    ]

type Target = Maybe FilePath

vocalizeOptions :: Options -> Target -> String
vocalizeOptions Options{..} target = unlines $ map concat
  [ [ "Plan:" ]
  , [ "- Read from "
    , "file " ++ optInput
    , "."
    ]
  ]

-- * Patch to optparse-applicative

-- | Like 'execParser', but parse given argument list rather than those from 'getArgs'.
execParser' :: [String] -> ParserInfo a -> IO a
execParser' = customExecParser' defaultPrefs

-- | Run a program description with custom preferences.
customExecParser' :: ParserPrefs -> [String] -> ParserInfo a -> IO a
customExecParser' pprefs args pinfo =
  handleParseResult $ execParserPure pprefs pinfo args


----------------------------------------------------------------------------
-- what follows has been taken from bnfc 2.9

-- | Target languages
data TargetLanguage =
  TargetC | TargetCpp | TargetCppNoStl
  | TargetHaskell | TargetHaskellGadt | TargetLatex
  | TargetJava | TargetOCaml | TargetPygments
  | TargetCheck
  deriving (Eq, Bounded, Enum, Ord)

-- | List of Haskell target.
haskellTargets :: [TargetLanguage]
haskellTargets = [ TargetHaskell, TargetHaskellGadt ]

instance Show TargetLanguage where
  show TargetC            = "C"
  show TargetCpp          = "C++"
  show TargetCppNoStl     = "C++ (without STL)"
  show TargetHaskell      = "Haskell"
  show TargetHaskellGadt  = "Haskell (with GADT)"
  show TargetLatex        = "Latex"
  show TargetJava         = "Java"
  show TargetOCaml        = "OCaml"
  show TargetPygments     = "Pygments"
  show TargetCheck        = "Check LBNF file"

-- | Which version of Alex is targeted?
data AlexVersion = Alex3
  deriving (Show,Eq,Ord,Bounded,Enum)

-- | Happy modes
data HappyMode = Standard | GLR
  deriving (Eq,Show,Bounded,Enum,Ord)

-- | Which parser generator for ocaml?
data OCamlParser = OCamlYacc | Menhir
    deriving (Eq,Show,Ord)

-- | Which Java backend?
data JavaLexerParser = JLexCup | JFlexCup | Antlr4
    deriving (Eq,Show,Ord)

data RecordPositions = RecordPositions | NoRecordPositions
    deriving (Eq,Show,Ord)

-- | How to represent token content in the Haskell backend?

data TokenText
  = StringToken      -- ^ Represent strings as @String@.
  | ByteStringToken  -- ^ Represent strings as @ByteString@.
  | TextToken        -- ^ Represent strings as @Data.Text@.
  deriving (Eq, Ord, Show)

-- | This is the option record that is passed to the different backends.
data SharedOptions = SharedOptions
  --- Option shared by at least 2 backends
  { lbnfFile    :: FilePath        -- ^ The input file BNFC processes.
  , lang        :: String          -- ^ The language we generate: the basename of 'lbnfFile'.
  , outDir      :: FilePath        -- ^ Target directory for generated files.
  , force       :: Bool            -- ^ Ignore errors as much as possible?
  , target      :: TargetLanguage  -- ^ E.g. @--haskell@.
  , make        :: Maybe String    -- ^ The name of the Makefile to generate or Nothing for no Makefile.
  , inPackage   :: Maybe String    -- ^ The hierarchical package to put the modules in, or Nothing.
  , linenumbers :: RecordPositions -- ^ Add and set line_number field for syntax classes
  --- Haskell specific:
  , inDir         :: Bool        -- ^ Option @-d@.
  , functor       :: Bool        -- ^ Option @--functor@.  Make AST functorial?
  , generic       :: Bool        -- ^ Option @--generic@.  Derive Data, Generic, Typeable?
  , alexMode      :: AlexVersion -- ^ Options @--alex@.
  , tokenText     :: TokenText   -- ^ Options @--bytestrings@, @--string-token@, and @--text-token@.
  , glr           :: HappyMode   -- ^ Happy option @--glr@.
  , xml           :: Int         -- ^ Options @--xml@, generate DTD and XML printers.
  , agda          :: Bool        -- ^ Option @--agda@. Create bindings for Agda?
  --- OCaml specific
  , ocamlParser   :: OCamlParser -- ^ Option @--menhir@ to switch to @Menhir@.
  --- Java specific
  , javaLexerParser :: JavaLexerParser
  --- C# specific
  , visualStudio  :: Bool        -- ^ Generate Visual Studio solution/project files.
  , wcf           :: Bool        -- ^ Windows Communication Foundation.
  } deriving (Eq, Ord, Show)

{- -- We take this opportunity to define the type of the backend functions.
type Backend = SharedOptions  -- ^ Options
            -> CF             -- ^ Grammar
            -> IO () -}

defaultOptions :: SharedOptions
defaultOptions = SharedOptions
  { lbnfFile        = error "lbnfFile not set"
  , lang            = error "lang not set"
  , outDir          = "."
  , force           = False
  , target          = TargetHaskell
  , make            = Nothing
  , inPackage       = Nothing
  , linenumbers     = NoRecordPositions
  -- Haskell specific
  , inDir           = False
  , functor         = False
  , generic         = False
  , alexMode        = Alex3
  , tokenText       = StringToken
  , glr             = Standard
  , xml             = 0
  , agda            = False
  -- OCaml specific
  , ocamlParser     = OCamlYacc
  -- Java specific
  , javaLexerParser = JLexCup
  -- C# specific
  , visualStudio    = False
  , wcf             = False
  }

-- | Check whether an option is unchanged from the default.
isDefault :: (Eq a)
  => (SharedOptions -> a)  -- ^ Option field name.
  -> SharedOptions         -- ^ Options.
  -> Bool
isDefault flg opts = flg opts == flg defaultOptions

{- -- | Return something in case option differs from default.
unlessDefault :: (Monoid m, Eq a)
  => (SharedOptions -> a)  -- ^ Option field name.
  -> SharedOptions         -- ^ Options.
  -> (a -> m)              -- ^ Action in case option differs from standard.
  -> m
unlessDefault flag opts f = unless (o == flag defaultOptions) $ f o
  where o = flag opts -}
