{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE TemplateHaskell #-}

module BNFC.Main where

import BNFC.Backends
import BNFC.CF
import BNFC.Interface.Backend
import BNFC.Interface.GlobalOptions
import BNFC.Prelude
-- (Options (..), getOptInput, getOptInputGo, isDryRun, options')

import System.Directory (getCurrentDirectory)
import System.Environment (getArgs)
import System.Exit (die, exitFailure)

import BNFC.Abs (Grammar)
import BNFC.Check.Run (checkGrammar, checkGrammarNoBackend)
import BNFC.Options
import BNFC.Options.Commands
import BNFC.Par (myLexer, pGrammar)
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
  => GlobalOptions
  -- ^ The global command-line options
  -> Grammar
  -- ^ The grammar file
  -> BackendOptions b
  -- ^ The backend-specific options
  -> ((Maybe Result, Maybe FilePath), Msgs)
runSpecialized globalOpts grammar backendOpts = runWriter $ do
  output $ unwords ["Checking", grammarFile]
  ruler2
  unless (null warns) $ do
    output "Warnings"
    ruler
    tell $ showError <$> warns
    ruler
  if (not . null) errs
    then do
      output "Errors"
      ruler
      tell $ showError <$> errs
      failReturn
    else case eitherLBNF of
      Left fatal -> do
        output "Fatal error"
        output (showError fatal)
        failReturn
      Right (lbnf, st) ->
        if optCheckOnly globalOpts
          then do
            output "Check complete. Not running backend due to --check-only"
            failReturn
          else do
            output "Check complete. Running backend..."
            let env = BackendEnv {envLbnf = lbnf, envGlobalOpts = globalOpts, envBackendOpts = backendOpts}
                files = runBackend @b env st
            return (Just files, outputDir)
 where
  failReturn = return (Nothing, outputDir)
  outputDir = optOutDir globalOpts
  output s = tell [s]
  ruler = output $ replicate 70 '-'
  ruler2 = output $ replicate 70 '='
  (warns, errs, eitherLBNF) = checkGrammar @b globalOpts backendOpts grammar
  grammarFile = getOptInputGo globalOpts
  showError err = concat [grammarFile, ":", show $ pretty err]

runBnfcGrammar :: Options -> Grammar -> ((Maybe Result, Maybe FilePath), Msgs)
runBnfcGrammar opts grammar =
  case command opts of
    -- Will add more commands here
    ListBackends -> undefined
    Check -> runCheck opts grammar
    (RunBackend backend) -> case backend of
      CmdAgda backendOpts -> runSpecialized @'Agda globalOpts grammar backendOpts
      CmdC backendOpts -> runSpecialized @'C globalOpts grammar backendOpts
      CmdCpp backendOpts -> runSpecialized @'Cpp globalOpts grammar backendOpts
      CmdHaskell backendOpts -> runSpecialized @'Haskell globalOpts grammar backendOpts
      CmdLatex backendOpts -> runSpecialized @'Latex globalOpts grammar backendOpts
      CmdJava backendOpts -> runSpecialized @'Java globalOpts grammar backendOpts
      CmdOCaml backendOpts -> runSpecialized @'OCaml globalOpts grammar backendOpts
      CmdTxt2Tags backendOpts -> runSpecialized @'Txt2Tags globalOpts grammar backendOpts
      CmdRust backendOpts -> runSpecialized @'Rust globalOpts grammar backendOpts
 where
  globalOpts = globalOptions opts

runCheck :: Options -> Grammar -> ((Maybe Result, Maybe FilePath), Msgs)
runCheck = undefined

runBnfcGrammarNoBackendCheck :: Options -> Grammar -> ((Maybe Result, Maybe FilePath), Msgs)
runBnfcGrammarNoBackendCheck opts grammar = runWriter $ do
  output "Note: You are using --no-backend-check which disables the backend-compatibility check"
  output "Note: There is a lower chance for the generated code to actually compile"
  output $ unwords ["Checking", grammarFile]
  ruler2
  unless (null warns) $ do
    output "Warnings"
    ruler
    tell $ showError <$> warns
    ruler
  if null errs
    then
      if optCheckOnly globalOpts
        then do
          output "Check complete. Not running backend due to --check-only"
          failReturn
        else do
          withExcept showError (except eitherLBNF)
            >>= ( \lbnf ->
                    case (command opts) of
                      ListBackends -> undefined
                      Check -> undefined
                      (RunBackend backend) -> case backend of
                        CmdAgda backendOpts ->
                          let env = BackendEnv {envLbnf = lbnf, envGlobalOpts = globalOpts, envBackendOpts = backendOpts}
                           in runBackendWithoutSt @'Agda env
                        CmdC backendOpts ->
                          let env = BackendEnv {envLbnf = lbnf, envGlobalOpts = globalOpts, envBackendOpts = backendOpts}
                           in runBackendWithoutSt @'C env
                        CmdCpp backendOpts ->
                          let env = BackendEnv {envLbnf = lbnf, envGlobalOpts = globalOpts, envBackendOpts = backendOpts}
                           in runBackendWithoutSt @'Cpp env
                        CmdHaskell backendOpts ->
                          let env = BackendEnv {envLbnf = lbnf, envGlobalOpts = globalOpts, envBackendOpts = backendOpts}
                           in runBackendWithoutSt @'Haskell env
                        CmdLatex backendOpts ->
                          let env = BackendEnv {envLbnf = lbnf, envGlobalOpts = globalOpts, envBackendOpts = backendOpts}
                           in runBackendWithoutSt @'Latex env
                        CmdJava backendOpts ->
                          let env = BackendEnv {envLbnf = lbnf, envGlobalOpts = globalOpts, envBackendOpts = backendOpts}
                           in runBackendWithoutSt @'Java env
                        CmdOCaml backendOpts ->
                          let env = BackendEnv {envLbnf = lbnf, envGlobalOpts = globalOpts, envBackendOpts = backendOpts}
                           in runBackendWithoutSt @'OCaml env
                        CmdTxt2Tags backendOpts ->
                          let env = BackendEnv {envLbnf = lbnf, envGlobalOpts = globalOpts, envBackendOpts = backendOpts}
                           in runBackendWithoutSt @'Txt2Tags env
                        CmdRust backendOpts ->
                          let env = BackendEnv {envLbnf = lbnf, envGlobalOpts = globalOpts, envBackendOpts = backendOpts}
                           in runBackendWithoutSt @'Rust env
                )
            & ( runExcept >.> \case
                  Left fatal -> do
                    output "Fatal error:"
                    output fatal
                    failReturn
                  Right files -> do
                    return (Just files, outputDir)
              )
    else do
      output "Errors"
      ruler
      tell $ showError <$> errs
      failReturn
 where
  globalOpts = globalOptions opts
  failReturn = return (Nothing, outputDir)
  (warns, errs, eitherLBNF) = checkGrammarNoBackend grammar
  output s = tell [s]
  ruler = output $ replicate 70 '-'
  ruler2 = output $ replicate 70 '='
  outputDir = optOutDir globalOpts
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
