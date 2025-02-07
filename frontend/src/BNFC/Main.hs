{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TemplateHaskell #-}

module BNFC.Main where

import BNFC.Backends
import BNFC.CF
import BNFC.Interface.Backend
import BNFC.Interface.GlobalOptions
import BNFC.Prelude
import System.Directory (getCurrentDirectory)
import System.Environment (getArgs)
import System.Exit (die, exitFailure)

import BNFC.Abs (Grammar)
import BNFC.Check.Run (checkGrammar, checkGrammarNoBackend)
import BNFC.Options -- (Options (..), getOptInput, getOptInputGo, isDryRun, options')
import BNFC.Options.Commands
import BNFC.Par (myLexer, pGrammar)
import BNFC.Template (switchCommands)
import BNFC.Write

type Err = Either String

-- | BNFC main.
bnfc :: IO ()
bnfc = bnfcArgs =<< getArgs

-- | Entrypoint with argument vector.
bnfcArgs :: [String] -> IO ()
bnfcArgs s = do
  opts <- options' s
  execRun opts =<< runBnfcOptions opts

-- | Entrypoint with parsed options.
bnfcOptions :: Options -> IO ()
bnfcOptions opts = execRun opts =<< runBnfcOptions opts

-- | Entrypoint with parsed options and parsed grammar.
bnfcGrammar :: Options -> Grammar -> IO ()
bnfcGrammar opts = execRun opts . runBnfcGrammar opts

-- * Entrypoints that do not 'exitFailure' unless I/O errors or options errors (TODO: also handle option errors).

type Msgs = [String]

execRun :: Options -> ((Maybe Result, Maybe FilePath), Msgs) -> IO ()
execRun opts (result, msgs) = do
  mapM_ putStrLn msgs
  case result of
    (Nothing, _) -> exitFailure
    (Just res, dir) ->
      if isDryRun opts
        then printResult dir res
        else writeResult dir res

-- | Entrypoint with argument vector.
runBnfcArgs :: [String] -> IO ((Maybe Result, Maybe FilePath), Msgs)
runBnfcArgs = runBnfcOptions <=< options'

-- | Entrypoint with parsed options.
runBnfcOptions :: Options -> IO ((Maybe Result, Maybe FilePath), Msgs)
runBnfcOptions opts = run opts <$> parseFile (getOptInput opts)
 where
  run =
    if optNoBackendCheck (globalOptions opts)
      then
        runBnfcGrammarNoBackendCheck
      else runBnfcGrammar

-- | Entrypoint with parsed options and grammar.
runSpecialized
  :: forall b
   . Backend b
  => BackendOptions b
  -- ^ The backend-specific options
  -> GlobalOptions
  -- ^ The global command-line options
  -> Grammar
  -- ^ The grammar file
  -> ((Maybe Result, Maybe FilePath), Msgs)
runSpecialized bo go gr = runWriter $ do
  output $ unwords ["Checking", grammarFile]
  ruler2
  unless (null warns) $ do
    output "Warnings"
    ruler
    tell $ map showError warns
    ruler
  if (not . null) errs
    then do
      output "Errors"
      ruler
      tell $ map showError errs
      failReturn
    else case eitherLBNF of
      Left fatal -> do
        output "Fatal error"
        output (showError fatal)
        failReturn
      Right (lbnf, st) ->
        if optCheckOnly go
          then do
            output "Check complete. Not running backend due to --check-only"
            failReturn
          else do
            output "Check complete. Running backend..."
            let env = BackendEnv {envLbnf = lbnf, envGlobalOpts = go, envBackendOpts = bo}
                files = runBackend @b env st
            return (Just files, outputDir)
 where
  failReturn = return (Nothing, outputDir)
  outputDir = optOutDir go
  output s = tell [s]
  ruler = output $ replicate 70 '-'
  ruler2 = output $ replicate 70 '='
  (warns, errs, eitherLBNF) = checkGrammar @b go bo gr
  grammarFile = getOptInputGo go
  showError err = concat [grammarFile, ":", show $ pretty err]

runBnfcGrammar :: Options -> Grammar -> ((Maybe Result, Maybe FilePath), Msgs)
runBnfcGrammar opts lbnf =
  $(switchCommands 'switchOn 'runSpecialized ['go, 'lbnf] ''Backends)
 where
  switchOn = command opts
  go = globalOptions opts

{-case command opts of
CTargetCheck bo -> runSpecialized @'TargetCheck bo go lbnf
CTargetAgda bo -> runSpecialized @'TargetAgda bo go lbnf
CTargetC bo -> runSpecialized @'TargetC bo go lbnf
CTargetCpp bo -> runSpecialized @'TargetCpp bo go lbnf
CTargetHaskell bo -> runSpecialized @'TargetHaskell bo go lbnf
CTargetTxt2Tags bo -> runSpecialized @'TargetTxt2Tags bo go lbnf
CTargetJava bo -> runSpecialized @'TargetJava bo go lbnf
CTargetLatex bo -> runSpecialized @'TargetLatex bo go lbnf
CTargetOCaml bo -> runSpecialized @'TargetOCaml bo go lbnf-}

runBnfcGrammarNoBackendCheck :: Options -> Grammar -> ((Maybe Result, Maybe FilePath), Msgs)
runBnfcGrammarNoBackendCheck opts grammar = runWriter $ do
  output "Note: You are using --no-backend-check which disables the backend-compatibility check"
  output "Note: There is a lower chance for the generated code to actually compile"
  output $ unwords ["Checking", grammarFile]
  ruler2
  unless (null warns) $ do
    output "Warnings"
    ruler
    tell $ map showError warns
    ruler
  if null errs
    then
      if optCheckOnly go
        then do
          output "Check complete. Not running backend due to --check-only"
          failReturn
        else do
          let result = runExcept $ do
                lbnf <- withExcept showError $ except eitherLBNF
                -- TODO: Fix Template
                -- let switchOn = command opts
                -- \$(switchCommands 'switchOn 'runBackendWithoutSt ['go, 'lbnf] ''Backends)
                case command opts of
                  CCheck b -> runBackendWithoutSt @'Check $ env lbnf b
                  CAgda b -> runBackendWithoutSt @'Agda $ env lbnf b
                  CC b -> runBackendWithoutSt @'C $ env lbnf b
                  CCpp b -> runBackendWithoutSt @'Cpp $ env lbnf b
                  CHaskell b -> runBackendWithoutSt @'Haskell $ env lbnf b
                  CTxt2Tags b -> runBackendWithoutSt @'Txt2Tags $ env lbnf b
                  CJava b -> runBackendWithoutSt @Java $ env lbnf b
                  CLatex b -> runBackendWithoutSt @Latex $ env lbnf b
                  COCaml b -> runBackendWithoutSt @OCaml $ env lbnf b
          case result of
            Left fatal -> do
              output "Fatal error:"
              output fatal
              failReturn
            Right files -> do
              return (Just files, outputDir)
    else do
      output "Errors"
      ruler
      tell $ showError <$> errs
      failReturn
 where
  env :: LBNF -> BackendOptions b -> BackendEnv b
  env lbnf backendOpts = BackendEnv {envLbnf = lbnf, envGlobalOpts = go, envBackendOpts = backendOpts}
  go = globalOptions opts
  failReturn = return (Nothing, outputDir)
  (warns, errs, eitherLBNF) = checkGrammarNoBackend grammar
  output s = tell [s]
  ruler = output $ replicate 70 '-'
  ruler2 = output $ replicate 70 '='
  outputDir = optOutDir go
  grammarFile = getOptInput opts
  showError err = concat [grammarFile, ":", show $ pretty err]

-- | Write to files.
writeResult :: Maybe FilePath -> Result -> IO ()
writeResult maybePath result = case maybePath of
  Just dir -> do
    writeFiles dir result
  Nothing -> do
    dir <- getCurrentDirectory
    writeFiles dir result

-- | Print result when dry-run option is chosen.
--   Does not write anything.
printResult :: Maybe FilePath -> Result -> IO ()
printResult maybePath result = do
  dir <- maybe getCurrentDirectory pure maybePath
  printFiles dir result

-- temporary function to produce abstract syntax
getAbs :: LBNF -> String
getAbs _res = undefined

parseFile :: FilePath -> IO Grammar
parseFile filename = dieIfError . pGrammar . myLexer =<< readFile filename

-- * Utilities

dieIfError :: Err a -> IO a
dieIfError = either die return

-- die :: String -> IO ()
-- die err = do
--   putStrLn err
--   exitFailure
