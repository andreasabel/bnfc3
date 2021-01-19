# LBNF Grammar

Elements of LBNF:

- ordinary grammar rules
- list pragmas: `separator`/`terminator` --> expanded into special rules
- `coercions` pragma --> expanded into coercion rules

Extended features:

- `rules` pragma --> expanded into rules, generate rule names
- `define` pragma

Lexer pragmas:

- `token` / `position token`: currently cannot mention other token categories
- `comment`

Backend instruction:

- `entrypoints` pragma
- `layout` (Haskell backend)

Special rule names:

- `_`:  Rule has to be e.g.
  ```
  _.  Exp9 ::= "(" Exp ")";
  ```

- `[]`: Rule has to be e.g.
  ```
  []. [Cat] ::= "only" "terminals"
  ```

- `(:)` cons
- `(:[])` singleton


Builtin token categories

- `Char`   : does unquoting, represented as `Char`
- `Integer`: natural number literal, represented as `Integer`
- `Double` : floating point literal, represented as `Double`

String-represented:

- `String`
- `Ident`  : Haskell identifier literal



# Internal representation

- should remember order of declarations so that the backend outputs stuff in the same order
  (remember the source position)

Elements of internal representation:

Base info:

- category:
  ```
  type UID   = Int
  data CatId
    = CatId  { catId :: UID, catName :: String }
    | BuiltinCat Builtin
    | TokenCat { catId :: UID, catName :: String }

  instance Eq CatId where
    (==) = (==) `on` catId ..

  data Cat
    = Cat CatId
    | ListCat IsNonEmpty Cat
    | CoerceCat Cat
  ```

- concrete syntax:
  map from Cat to their rules (rulenames and productions (right hand sides))

- abstract syntax:
  map from Cat to (RuleName,[Cat]) (AST)

- lexical syntax:
  map from TokenCat to regular expression

Additional info:

- whitespace forms (comments)
  * single line comments
  * block comments

- layout stuff

- entrypoints (Set of Cat)
