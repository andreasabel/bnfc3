module BNFC.Backend.Latex where

import Options.Applicative

data LatexBackendOptions = LatexOpts

latexParser :: Parser LatexBackendOptions
latexParser = pure LatexOpts

data LatexBackendState
