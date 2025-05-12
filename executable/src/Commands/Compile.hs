{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}

module Commands.Compile (module X, runCompile, runCompileResults, CompileResult (..)) where

import BNFC.Abs (Grammar)
import BNFC.Backends
import BNFC.Check
import BNFC.Interface
import BNFC.Prelude
import System.Directory (getCurrentDirectory)

import Commands.Compile.Options
import Commands.Compile.Options qualified as X
import Commands.Compile.Write
import Commands.Utils

data CompileResult = CR {compileOutputs :: Maybe FileOutputs, compileDir :: Maybe FilePath}

noCompileResult :: CompileResult
noCompileResult = CR Nothing Nothing

runCompile :: CompileOptions -> BackendCommand -> IO (CompileResult, [Text])
runCompile compileOpts backend = runCompileResults compileOpts backend

runCompileResults
  :: CompileOptions -> BackendCommand -> IO (CompileResult, [Text])
runCompileResults compileOpts backend = do
  grammar <- parseFile $ optInput compileOpts
  let run =
        if optNoBackendCheck compileOpts
          then runBnfcGrammarNoBackendCheck
          else runBnfcGrammar
  let (result, logs) = runIdentity . runCommandT $ run grammar compileOpts backend
  (_, moreLogs) <- runCommandM $ execRun compileOpts result
  pure (result, logs ++ moreLogs)

-- | Finish up computation by outputting logs and writing files
execRun :: CompileOptions -> CompileResult -> CommandM ()
execRun opts result = do
  case compileOutputs result of
    Nothing -> output "No files emitted"
    Just res ->
      if optDryRun opts
        then printResult (compileDir result) res
        else writeResult (compileDir result) res

runBnfcGrammar
  :: Grammar -> CompileOptions -> BackendCommand -> CommandT Identity CompileResult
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
  -> CommandT Identity CompileResult
runSpecialized compileOpts grammar backendOpts = do
  output $ "Checking " <> pack inputFile
  result <-
    handleCheckResult inputFile (checkGrammar @b compileOpts backendOpts checkOptions grammar)
  case result of
    Nothing -> do
      output "Execution stopped due to previous errors"
      pure noCompileResult
    Just (lbnf, st) ->
      if optCheckOnly compileOpts
        then do
          output "Check complete. Not running backend due to --check-only"
          pure noCompileResult
        else do
          output "Check complete. Running backend..."
          let env = BackendEnv {envLbnf = lbnf, envCompileOpts = compileOpts, envBackendOpts = backendOpts}
              files = runBackend' @b env st
          return $ CR (Just files) (optOutDir compileOpts)
 where
  inputFile = optInput compileOpts
  checkOptions =
    defaultCheckOptions
      { coListPragmasDefaultRight = preferredListExpansion @b == LERight
      }

runBnfcGrammarNoBackendCheck
  :: Grammar -> CompileOptions -> BackendCommand -> CommandT Identity CompileResult
runBnfcGrammarNoBackendCheck grammar compileOpts backend = do
  output "Note: You are using --no-backend-check which disables the backend-compatibility check"
  output "Note: There is a lower chance for the generated code to actually compile"
  output $ "Checking " <> pack (optInput compileOpts)
  result <-
    handleCheckResult (optInput compileOpts) (checkGrammarNoBackend defaultCheckOptions grammar)
  case result of
    Nothing -> do
      output "Execution stopped due to previous errors"
      pure noCompileResult
    Just lbnf -> do
      if optCheckOnly compileOpts
        then do
          output "Check complete. Not running backend due to --check-only"
          pure noCompileResult
        else do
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
            & ( runExcept >.> \case
                  Left fatal -> do
                    output "Backend state initialization failed:"
                    output (pack fatal)
                    pure noCompileResult
                  Right files -> do
                    return $ CR (Just files) (optOutDir compileOpts)
              )

-- | Write to files.
writeResult :: Maybe FilePath -> FileOutputs -> CommandM ()
writeResult maybePath files = case maybePath of
  Just dir -> do
    writeFiles dir files
  Nothing -> do
    dir <- lift getCurrentDirectory
    writeFiles dir files

-- | Print result when dry-run option is chosen.
--   Does not write anything.
printResult :: Maybe FilePath -> FileOutputs -> CommandM ()
printResult maybePath files = do
  dir <- maybe (lift getCurrentDirectory) pure maybePath
  printFiles dir files
