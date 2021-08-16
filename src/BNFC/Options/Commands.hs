-- | Commands Subparsers.

module BNFC.Options.Commands where

import BNFC.Prelude

import BNFC.Backend.C               ( CBackendOptions, cParser )
import BNFC.Backend.CPP             ( CppBackendOptions, cppParser )
import BNFC.Backend.Haskell.Options ( HaskellBackendOptions, haskellParser )
import BNFC.Backend.Java            ( JavaBackendOptions, javaParser )
import BNFC.Backend.Latex           ( LatexBackendOptions, latexParser )
import BNFC.Backend.OCaml           ( OcamlBackendOptions, ocamlParser )

import Options.Applicative


-- | subcommands parser.
commandsParser :: Parser Command
commandsParser = hsubparser

  (  command "c" (info (C <$> cParser) (progDesc "Output C code"))

  <> command "cpp" (info (Cpp <$> cppParser) (progDesc "Output C++ code"))

  <> command "haskell" (info (Haskell <$> haskellParser)
    (progDesc "Output Haskell code for use with Alex and Happy (default)"))

  <> command "java" (info (Java <$> javaParser) (progDesc "Output Java code"))

  <> command "latex" (info (Latex <$> latexParser)
    (progDesc "Output LaTeX code to generate a PDF description of the language"))

  <> command "ocaml" (info (OCaml <$> ocamlParser) (progDesc "Output Ocaml code"))

  <> command "check" (info (pure Check) (progDesc "Just check the input LBNF file. No output."))
  )

data Command
  = C CBackendOptions
  | Cpp CppBackendOptions
  | Haskell HaskellBackendOptions
  | Java JavaBackendOptions
  | Latex LatexBackendOptions
  | OCaml OcamlBackendOptions
  | Check
