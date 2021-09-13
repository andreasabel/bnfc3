module BNFC.Backend.Latex where

import Options.Applicative

data LatexBackendOptions = LatexOpts

latexOptionsParser :: Parser LatexBackendOptions
latexOptionsParser = pure LatexOpts

data LatexBackendState
