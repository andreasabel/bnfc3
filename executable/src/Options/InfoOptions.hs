-- | Info options.
module Options.InfoOptions (infoOpts) where

import BNFC.Prelude
import Options.Applicative

import License
import Version

infoOpts :: Parser (a -> a)
infoOpts = versionOpt <*> numericVersion <*> numericVersionLib <*> licenseOpt

versionOpt :: Parser (a -> a)
versionOpt =
  infoOption (unwords versionWords)
    $ long "version"
    <> help "Show version info."

versionWords :: [String]
versionWords = [bnfcName, "version", execVersion, "(library version", bnfcVersion <> ")"]

numericVersion :: Parser (a -> a)
numericVersion =
  infoOption execVersion
    $ long "numeric-version"
    <> help "Show just version number for the executable."

numericVersionLib :: Parser (a -> a)
numericVersionLib =
  infoOption bnfcVersion
    $ long "numeric-version-lib"
    <> help "Show just version number for the library."

licenseOpt :: Parser (a -> a)
licenseOpt =
  infoOption license
    $ long "license"
    <> help (unwords ["Show", bnfcName, "license text."])
