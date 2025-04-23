module Version (execVersion) where

import Data.List (intercalate)
import Data.Version (Version (versionBranch))
import Prelude (String, map, show, ($))

import Paths_BNFC3 qualified as Paths

-- | The program version obtained from the cabal file.
execVersion :: String
execVersion = intercalate "." $ map show $ versionBranch Paths.version
