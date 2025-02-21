-- | Info options.
module Options.InfoOptions where

import BNFC.Prelude
import Options.Applicative

import License
import Options.Version

-- info options

versionOption :: Parser (a -> a)
versionOption =
  infoOption (unwords versionWords)
    $ long "version"
    <> help "Show version info."

versionWords :: [String]
versionWords = [bnfcName, "version", version, "(library version", bnfcVersion <> ")"]

numericVersionOption :: Parser (a -> a)
numericVersionOption =
  infoOption version
    $ long "numeric-version"
    <> help "Show just version number."

licenseOption :: Parser (a -> a)
licenseOption =
  infoOption license
    $ long "license"
    <> help (unwords ["Show", bnfcName, "license text."])
