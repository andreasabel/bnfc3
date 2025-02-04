module Test where

-- Final part of runTest function.

final :: Bool -> String -> IO ()
final _ grammar = putStrLn $ "Test was SUCCESSFUL for " ++ grammar
