module BNFC.Backends.Internal where

import BNFC.Prelude

data Backends
  = Agda
  | C
  | Cpp
  | Haskell
  | Latex
  | Java
  | OCaml
  | Txt2Tags
  | Check
  | Rust
  deriving (Bounded, Enum, Eq, Ord)
