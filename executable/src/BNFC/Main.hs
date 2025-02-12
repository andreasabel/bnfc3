-- {-# LANGUAGE AllowAmbiguousTypes #-}
-- {-# LANGUAGE DataKinds #-}
-- {-# LANGUAGE TemplateHaskell #-}

-- module BNFC.Main where

-- import BNFC.Prelude

-- -- (Options (..), getOptInput, getOptInputGo, isDryRun, options')

-- import System.Environment (getArgs)

-- import BNFC.Commands
-- import BNFC.Commands.Check (runCheck)
-- import BNFC.Commands.Compile (runCompile)
-- import BNFC.Options

-- -- type Err = Either String

-- -- | BNFC main.
-- bnfc :: IO ()
-- bnfc = bnfcArgs =<< getArgs

-- -- | Entrypoint with argument vector.
-- bnfcArgs :: [String] -> IO ()
-- bnfcArgs s =
--   options' s >>= \case
--     Check opts -> runCheck opts
--     Compile compileOpts backendOpts -> runCompile compileOpts backendOpts
--     ListBackends -> return ()

-- -- | Entrypoint with parsed options.
-- bnfcOptions :: Options -> IO ()
-- bnfcOptions opts = execRun opts =<< runBnfcOptions opts

-- -- | Entrypoint with parsed options and parsed grammar.
-- bnfcGrammar :: Options -> Grammar -> IO ()
-- bnfcGrammar opts = execRun opts . runBnfcGrammar opts

-- | Entrypoint with argument vector.
-- Wow nice worra ilksielk
-- runBnfcArgs :: [String] -> IO ((Maybe Result, Maybe FilePath), Msgs)
-- runBnfcArgs = runBnfcOptions <=< options'

-- -- | Entrypoint with parsed options.
-- runBnfcOptions :: Options -> IO ((Maybe Result, Maybe FilePath), Msgs)
-- runBnfcOptions opts = run opts <$> parseFile (getOptInput opts)
--  where
--   run =
--     if optNoBackendCheck (CompileOptions opts)
--       then
--         runBnfcGrammarNoBackendCheck
--       else runBnfcGrammar
