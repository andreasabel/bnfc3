module Test where

import System.Exit (exitFailure)

-- Final part of runTest function.

final :: Bool -> String -> IO ()
final absEqual grammar =
  if absEqual
    then do
      putStrLn $ "Test was SUCCESSFUL for " ++ grammar
    else exitFailure
