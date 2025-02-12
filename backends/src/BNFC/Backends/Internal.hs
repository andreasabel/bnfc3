module BNFC.Backends.Internal where

import BNFC.Prelude

data Backends
  = Agda
  | C
  | Cpp
  | Haskell
  | Java
  | Latex
  | OCaml
  | Rust
  | Txt2Tags
  deriving (Bounded, Enum, Eq, Ord)
