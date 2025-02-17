{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}

module Commands.Compile (module X, runCompile, runCompileResults, CompileResult) where

import BNFC.Abs (Grammar)
import BNFC.Backends
import BNFC.Check
import BNFC.Interface
import BNFC.Par (myLexer, pGrammar)
import BNFC.Prelude
import System.Directory (getCurrentDirectory)
import System.Exit (die, exitFailure)

import Commands.Compile.Options
import Commands.Compile.Options qualified as X
import Write

type CompileResult = ((Maybe Result, Maybe FilePath), Msgs)

runCompile :: CompileOptions -> BackendCommand -> IO CompileResult
runCompile compileOpts backend = runCompileResults compileOpts backend

runCompileResults :: CompileOptions -> BackendCommand -> IO ((Maybe Result, Maybe FilePath), Msgs)
runCompileResults compileOpts backend = do
  grammar <- parseFile $ optInput compileOpts
  let run =
        if optNoBackendCheck compileOpts
          then runBnfcGrammarNoBackendCheck
          else runBnfcGrammar
  return (run grammar compileOpts backend) >>=/ execRun compileOpts

type Msgs = [String]

-- | Finish up computation by outputting logs and writing files
execRun :: CompileOptions -> ((Maybe Result, Maybe FilePath), Msgs) -> IO ()
execRun opts (result, msgs) = do
  mapM_ putStrLn msgs
  case result of
    (Nothing, _) -> exitFailure
    (Just res, dir) ->
      if optDryRun opts
        then printResult dir res
        else writeResult dir res

runBnfcGrammar
  :: Grammar -> CompileOptions -> BackendCommand -> ((Maybe Result, Maybe FilePath), Msgs)
runBnfcGrammar grammar compileOpts = \case
  CmdAgda backendOpts -> runSpecialized @'Agda compileOpts grammar backendOpts
  CmdC backendOpts -> runSpecialized @'C compileOpts grammar backendOpts
  CmdCpp backendOpts -> runSpecialized @'Cpp compileOpts grammar backendOpts
  CmdHaskell backendOpts -> runSpecialized @'Haskell compileOpts grammar backendOpts
  CmdLatex backendOpts -> runSpecialized @'Latex compileOpts grammar backendOpts
  CmdJava backendOpts -> runSpecialized @'Java compileOpts grammar backendOpts
  CmdOCaml backendOpts -> runSpecialized @'OCaml compileOpts grammar backendOpts
  CmdTxt2Tags backendOpts -> runSpecialized @'Txt2Tags compileOpts grammar backendOpts
  CmdRust backendOpts -> runSpecialized @'Rust compileOpts grammar backendOpts

-- | Entry point for the backend-specific compilation pipeline (i.e.
-- running all checks and producing a result)
runSpecialized
  :: forall b
   . Backend b
  => CompileOptions
  -- ^ The global command-line options
  -> Grammar
  -- ^ The grammar file
  -> BackendOptions b
  -- ^ The backend-specific options
  -> ((Maybe Result, Maybe FilePath), Msgs)
runSpecialized compileOpts grammar backendOpts = runWriter $ do
  output $ unwords ["Checking", grammarFile]
  ruler2
  unless (null infos) $ do
    output "Informative messages:"
    ruler
    tell $ showError <$> infos
    ruler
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
        if optCheckOnly compileOpts
          then do
            output "Check complete. Not running backend due to --check-only"
            failReturn
          else do
            output "Check complete. Running backend..."
            let env = BackendEnv {envLbnf = lbnf, envCompileOpts = compileOpts, envBackendOpts = backendOpts}
                files = runBackend @b env st
            return (Just files, outputDir)
 where
  failReturn = return (Nothing, outputDir)
  outputDir = optOutDir compileOpts
  output s = tell [s]
  ruler = output $ replicate 70 '-'
  ruler2 = output $ replicate 70 '='
  (messages, eitherLBNF) = checkGrammar @b compileOpts backendOpts grammar
  warns = checkWarnings messages
  errs = checkDeferredErrors messages
  infos = checkInformative messages
  grammarFile = optInput compileOpts
  showError err = concat [grammarFile, ":", show $ pretty err]

runBnfcGrammarNoBackendCheck
  :: Grammar -> CompileOptions -> BackendCommand -> ((Maybe Result, Maybe FilePath), Msgs)
runBnfcGrammarNoBackendCheck grammar compileOpts backend = runWriter $ do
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
      if optCheckOnly compileOpts
        then do
          output "Check complete. Not running backend due to --check-only"
          failReturn
        else do
          withExcept showError (except eitherLBNF)
            >>= ( \lbnf ->
                    case backend of
                      CmdAgda backendOpts ->
                        let env = BackendEnv {envLbnf = lbnf, envCompileOpts = compileOpts, envBackendOpts = backendOpts}
                         in runBackendWithoutSt @'Agda env
                      CmdC backendOpts ->
                        let env = BackendEnv {envLbnf = lbnf, envCompileOpts = compileOpts, envBackendOpts = backendOpts}
                         in runBackendWithoutSt @'C env
                      CmdCpp backendOpts ->
                        let env = BackendEnv {envLbnf = lbnf, envCompileOpts = compileOpts, envBackendOpts = backendOpts}
                         in runBackendWithoutSt @'Cpp env
                      CmdHaskell backendOpts ->
                        let env = BackendEnv {envLbnf = lbnf, envCompileOpts = compileOpts, envBackendOpts = backendOpts}
                         in runBackendWithoutSt @'Haskell env
                      CmdLatex backendOpts ->
                        let env = BackendEnv {envLbnf = lbnf, envCompileOpts = compileOpts, envBackendOpts = backendOpts}
                         in runBackendWithoutSt @'Latex env
                      CmdJava backendOpts ->
                        let env = BackendEnv {envLbnf = lbnf, envCompileOpts = compileOpts, envBackendOpts = backendOpts}
                         in runBackendWithoutSt @'Java env
                      CmdOCaml backendOpts ->
                        let env = BackendEnv {envLbnf = lbnf, envCompileOpts = compileOpts, envBackendOpts = backendOpts}
                         in runBackendWithoutSt @'OCaml env
                      CmdTxt2Tags backendOpts ->
                        let env = BackendEnv {envLbnf = lbnf, envCompileOpts = compileOpts, envBackendOpts = backendOpts}
                         in runBackendWithoutSt @'Txt2Tags env
                      CmdRust backendOpts ->
                        let env = BackendEnv {envLbnf = lbnf, envCompileOpts = compileOpts, envBackendOpts = backendOpts}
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
  failReturn = return (Nothing, outputDir)
  (messages, eitherLBNF) = checkGrammarNoBackend grammar
  warns = checkWarnings messages
  errs = checkDeferredErrors messages
  output s = tell [s]
  ruler = output $ replicate 70 '-'
  ruler2 = output $ replicate 70 '='
  outputDir = optOutDir compileOpts
  grammarFile = optInput compileOpts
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

-- * Utilities

parseFile :: FilePath -> IO Grammar
parseFile filename = dieIfError . pGrammar . myLexer =<< readFile filename

dieIfError :: Err a -> IO a
dieIfError = either die return

type Err = Either String
