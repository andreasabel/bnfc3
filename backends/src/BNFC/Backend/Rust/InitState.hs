module BNFC.Backend.Rust.InitState where

import BNFC.CF (_lbnfSymbolsKeywords)
import BNFC.Interface
import BNFC.Prelude
import Data.Map qualified as Map
import Data.Set qualified as Set

import BNFC.Backend.Rust.State
import BNFC.Backend.Rust.Utilities.Abs
import BNFC.Backend.Rust.Utilities.Constraint
import BNFC.Backend.Rust.Utilities.Convert
import BNFC.Backend.Rust.Utilities.InitStateM

rustInitState :: forall b. RustConstraint b => BackendEnv b -> Except String (BackendState b)
rustInitState env =
  return
    . mkRustBackendState idents abs usesAlloc
    $ fix generics
 where
  idents =
    Map.fromList . (flip evalState) 0 . mapM genName . Map.keys . _lbnfSymbolsKeywords . envLbnf $ env
  (abs, generics, identsMap, usesAlloc) = runInitStateM (genRustAbs @b) env

  genName :: String1 -> State Int (String1, Text1)
  genName name = case nameToken (fromString1 name) of
    Just n2 -> pure (name, n2)
    Nothing -> do
      i <- get
      modify succ
      pure (name, mkSym i)
   where
    mkSym i = newUnsafe "SYM_" ++? toText i

  fix :: GenericParams -> GenericParams
  fix genericsMap = let gm = computeTypeDependencies genericsMap in if genericsMap == gm then gm else fix gm

  computeTypeDependencies
    :: GenericParams -> GenericParams
  computeTypeDependencies genericsMap =
    Map.fromList $ fmap extendGenericsFromDependent $ Map.toList genericsMap
   where
    extendGenericsFromDependent :: (Ident, Set GenericParam) -> (Ident, Set GenericParam)
    extendGenericsFromDependent (ident, gs) = case Map.lookup ident identsMap of
      Just idents ->
        ( ident
        , Set.union gs . Set.unions . mapMaybe (flip Map.lookup genericsMap) $ Set.toList idents
        )
      Nothing -> (ident, gs)

nameToken :: Text1 -> Maybe Text1
nameToken t =
  if isSafeKw t
    then Just $ "KW_" ?++ t
    else symN (toText t) <&> \t2 -> sym ++? t2
 where
  sym = newUnsafe "SYM_"
  isSafeKw t1 = let (x, xs) = uncons t1 in isAsciiLetter x && all isOk (unpack xs)
  isAsciiLetter x = isAsciiLower x || isAsciiUpper x
  isOk x = isAsciiLetter x || x == '_' || isDigit x

  symN :: Text -> Maybe Text
  symN = \case
    "<" -> Just "lt"
    "<<" -> Just "double_lt"
    "<=" -> Just "lte"
    ">" -> Just "gt"
    ">>" -> Just "double_gt"
    ">=" -> Just "gte"
    "?" -> Just "question_mark"
    "!" -> Just "exclamation_mark"
    "_" -> Just "underscore"
    "\"" -> Just "double_quote"
    "'" -> Just "single_quote"
    "`" -> Just "backtick"
    "#" -> Just "pound"
    "$" -> Just "dollar"
    "%" -> Just "percent"
    ":" -> Just "colon"
    "::" -> Just "double_colon"
    ";" -> Just "semicolon"
    "," -> Just "comma"
    "." -> Just "dot"
    ".." -> Just "double_dot"
    "(" -> Just "lparen"
    ")" -> Just "rparen"
    "[" -> Just "l_square_bracket"
    "]" -> Just "r_square_bracket"
    "{" -> Just "l_curly_bracket"
    "}" -> Just "r_curly_bracket"
    "|" -> Just "bar"
    "+" -> Just "plus"
    "++" -> Just "double_plus"
    "*" -> Just "star"
    "**" -> Just "double_star"
    "/" -> Just "slash"
    "//" -> Just "double_slash"
    "/*" -> Just "slash_star"
    "*/" -> Just "star_slash"
    "{-" -> Just "haskell_comment_start"
    "-}" -> Just "haskell_comment_end"
    "-" -> Just "hyphen"
    "--" -> Just "double_hyphen"
    "=" -> Just "eq"
    "==" -> Just "double_eq"
    "===" -> Just "triple_eq"
    ":=" -> Just "colon_eq"
    "::=" -> Just "double_colon_eq"
    "->" -> Just "right_arrow"
    "=>" -> Just "double_arrow"
    ">=>" -> Just "kleisli_arrow"
    ">>=" -> Just "bind_arrow"
    "=<<" -> Just "left_bind_arrow"
    "<-" -> Just "left_arrow"
    _ -> Nothing
