module Commands.Utils where

import BNFC.Abs
import BNFC.Check
import BNFC.Par (myLexer, pGrammar)
import BNFC.Prelude
import Data.Text qualified as Text
import System.Exit (die)

-- * Command monad

-- | Command monad transformer, that is, a 'State' transformer to which you
-- may output 'Text' logs
type CommandT = StateT [Text]

-- | Command monad, that is, a 'StateT' to which you may output 'Text' logs
-- and lift 'IO' actions
type CommandM = CommandT IO

runCommandT :: Monad m => CommandT m a -> m (a, [Text])
runCommandT command = mapSnd reverse <$> runStateT command []

runCommandM :: CommandM a -> IO (a, [Text])
runCommandM = runCommandT

-- * CheckResult

-- | Prints the 'CheckResult' to the 'CommandT' monad, and if the result is
-- a success, returns 'Just' the result
handleCheckResult :: Monad m => FilePath -> CheckResult a -> CommandT m (Maybe a)
handleCheckResult file res = do
  let informative = getCheckInformative res
  if null informative
    then
      ruler >> output "No info messages"
    else do
      ruler2
      output "Messages:"
      mapM_ (showFile file) informative

  let warnings = getCheckWarnings res
  if null warnings
    then
      ruler >> output "No warnings"
    else do
      ruler2
      output "Warnings:"
      mapM_ (showFile file) warnings

  case res of
    CheckSuccess _ res -> do
      ruler
      output "No errors"
      pure $ Just res
    CheckFailure msgs maybeFatal -> do
      ruler2
      output "Errors:"
      mapM_ (showFile file) (checkDeferredErrors msgs)
      mapM_ (showFile file) maybeFatal
      pure Nothing

-- * Output utilities

-- | Outputs a message
output :: Monad m => Text -> CommandT m ()
output text = modify (text :)

-- | Prepends a file name to the message, before outputting it
showFile :: Monad m => Pretty a => FilePath -> a -> CommandT m ()
showFile file a = output $ mconcat [pack file, ":", pack . show $ pretty a]

-- | Outputs a narrow ruler @---@
ruler :: Monad m => CommandT m ()
ruler = rulerC "-"

-- | Outputs a wide ruler @===@
ruler2 :: Monad m => CommandT m ()
ruler2 = rulerC "="

-- | Outputs a ruler made up by 70 of the given text
rulerC :: Monad m => Text -> CommandT m ()
rulerC c = output $ Text.replicate 70 c

-- * Reading grammar files

-- | Reads and parses a grammar file. Exits if the parse is unsuccessful
parseFile :: FilePath -> IO Grammar
parseFile filename = dieIfError . pGrammar . myLexer =<< readFile filename

-- * Other utilities

-- | Unwraps the 'Right' value, exiting with the 'Left' value if present
dieIfError :: Either String a -> IO a
dieIfError = either die return
