module BNFC.Version (bnfcVersion) where

import Data.List (intercalate)
import Data.Version (Version (versionBranch))
import Prelude (String, map, show, ($))

import Paths_bnfc3_lib qualified as Paths

-- | The program version obtained from the cabal file.
bnfcVersion :: String
bnfcVersion = intercalate "." $ map show $ versionBranch Paths.version
