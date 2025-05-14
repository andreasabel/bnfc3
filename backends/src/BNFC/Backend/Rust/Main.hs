{-# LANGUAGE QuasiQuotes #-}

module BNFC.Backend.Rust.Main (rustMain) where

import BNFC.CF
import BNFC.Interface
import BNFC.Prelude
import Data.List (sortBy)
import Data.Map qualified as Map
import Data.String.Interpolate (i, __i)

import BNFC.Backend.Rust.Options (noFlatAst)
import BNFC.Backend.Rust.Utilities.Abs (Ident (..))
import BNFC.Backend.Rust.Utilities.Constraint
import BNFC.Backend.Rust.Utilities.Convert (lalrCatName)
import BNFC.Backend.Rust.Utilities.Mod
import BNFC.Backend.Rust.Utilities.Path
import BNFC.Backend.Rust.Utilities.StaticFiles

rustMain :: RustConstraint b => BackendExec b FileOutputs
rustMain = do
  lbnf <- asks envLbnf
  let entrypoints = fst <$> sortBy (compare `on` snd) (Map.toList $ _lbnfEntryPoints lbnf)
  case entrypoints of
    [] -> pure []
    (epc : _) -> genMainEP epc

genMainEP :: RustConstraint b => Cat -> BackendExec b FileOutputs
genMainEP cat =
  do
    genBy <- modGenBy ModMain
    path <- pathMod ModMain
    alloc <- asks envBackendOpts <&> noFlatAst <&> not
    let lalrEntry = case lalrCatName cat of
          Ident x -> x
        baseEntry = getBase cat <&> toText
        ty = toType cat
        main = mainFile alloc lalrEntry baseEntry ty
        file =
          [__i|
        #{genBy}
        #{main}
        |]
    pure
      [FileContents path file]

toType :: Cat -> Text
toType (ListCat c) = [i|Vec<#{toType c}>|]
toType (CoerceCat c _) = toTypeBC (BaseCat c)
toType (Cat c) = toTypeBC c -- todo, is this ok?

toTypeBC :: BaseCat -> Text
toTypeBC (BuiltinCat BChar) = "char"
toTypeBC (BuiltinCat BDouble) = "f64" -- TODO: base this on command-line options
toTypeBC (BuiltinCat BInteger) = "usize"
toTypeBC (BuiltinCat BString) = "String"
toTypeBC (IdentCat _) = "String"
toTypeBC (TokenCat c) = toText c
toTypeBC (BaseCat c) = [i|#{toText c}<()>|]

getBase :: Cat -> Maybe CatName
getBase = \case
  (Cat (BuiltinCat _)) -> Nothing
  (Cat (IdentCat _)) -> Just "Ident"
  (Cat (TokenCat c)) -> Just c
  (Cat (BaseCat c)) -> Just c
  (ListCat c) -> getBase c
  (CoerceCat c _) -> Just c

mainFile :: Bool -> Text -> Maybe Text -> Text -> Text
mainFile alloc lalrEntry baseEntry entryTy =
  let e = "" :: Text
      baseImport = case baseEntry of
        Just x -> "use parser::abs::" <> x <> ";\n"
        Nothing -> ""
      allocIf = bool e "&alloc, " alloc
      allocNew = bool e "let alloc = Bump::new();    \n" alloc
      allocImport = bool e "use bumpalo::Bump;\n" alloc
   in [i|
use std::io::{stdin, Read};
use std::process::exit;
use std::time::Instant;

#{allocImport}#{baseImport}use parser::{lexer::Token, parser::#{lalrEntry}Parser};

\#[derive(Default, Debug)]
struct Config {
    help: bool,
    no_debug: bool,
    no_print: bool,
    no_timings: bool,
    source_file: Option<String>,
}

impl Config {
    fn from_args() -> Self {
        std::env::args().skip(1).fold(Self::default(), |mut prev, arg| {
            match arg.as_str() {
                "-h" | "-H" | "-?" => prev.help = true,
                "-t" | "-T" => prev.no_timings = true,
                "-d" | "-D" => prev.no_debug = true,
                "-p" | "-P" => prev.no_print = true,
                "--" => prev.source_file = None,
                x if x.starts_with("-") => {
                    eprintln!("Unknown argument '{x}'");
                    exit(-1);
                }
                _ => prev.source_file = Some(arg),
            }
            prev
        })
    }
}

static HELP: &str = r"
Usage:
    (1) <binary> [-htdp] <file> OR
    (2) <binary> [-htdp]

    (1) parses the provided file and (2) parses the content
    provided as stdin.

Flags:
    -h/-? -- shows the help menu
    -t    -- does not show the timings
    -d    -- does not print the debug (ast) representation
    -p    -- does not print the linearized tree representation
";

fn main() {
    let cfg = Config::from_args();
    if cfg.help {
        println!("{HELP}");
        exit(-1);
    }
    let input = match cfg.source_file.as_deref() {
        Some(fpath) => std::fs::read_to_string(fpath).unwrap(),
        None => {
            let mut s = String::new();
            stdin().lock().read_to_string(&mut s).unwrap();
            s
        }
    };
    parse_and_print(&input, &cfg);
}

fn parse_and_print(s: &str, c: &Config) {
    let start = Instant::now();

    #{allocNew}let (parsed, parse_time): (#{entryTy}, Instant) =
        match #{lalrEntry}Parser::new().parse(#{allocIf}Token::lexer_for_lalrpop(s)) {
            Ok(g) => (g, Instant::now()),
            Err(e) => {
                eprintln!("Error during parsing: {e:?}");
                if !c.no_timings {
                    println!("Took {}ms", start.elapsed().as_millis());
                }
                exit(-1);
            }
        };

    if !c.no_debug {
        println!("Abstract syntax (debug representation):\\n{parsed:?}");
    }
    if !c.no_print {
        println!("\\nLinearized tree:\\n{parsed}");
    }
    if !c.no_timings {
        println!("Time taken:");
        println!(
            " - Parsing: {}ms",
            parse_time.duration_since(start).as_millis()
        );
        println!(" - Printing: {}ms", parse_time.elapsed().as_millis());
    }
}
|]
