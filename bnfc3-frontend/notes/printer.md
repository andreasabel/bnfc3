Discussion 2021-05-19

```haskell
type RHS  = [Item]

type AST' = Map Type (Map Label ([Type], Map Prec RHS))

prAST :: AST -> Doc
prAST ast = vsep $ map (uncurry prTyp) $ Map.toList ast

prTyp :: Type -> Map Label (Map Prec RHS)) -> Doc
prTyp t m = vcat $ concat
  [ [ prHeader t ]
  , concatMap (indent 2 . uncurry (prRules t)) $ Map.toList m
  ]
  where
  prHeader = hsep [ "instance", "Print", pretty t, "where" ]

prRules :: Type -> Label -> Map Prec RHS -> [Doc]
prRules t l = map (uncurry (prCase t l)) . Map.toList

prCase :: Type -> Label -> Prec -> RHS -> Doc
prCase t l n rhs = hsep
  [ "prt"
  , text (show n)
  , prPattern l rhs
  , "="
  , prRhs rhs
  ]
```

```ebnf
ADecl.   Arg    ::= Type Id ;

separator nonempty Arg "," ;
```

generates rules
```
(:[]).  [Arg] ::= Arg;
(:).    [Arg] ::= Arg "," [Arg];
```

```haskell
(ListType (BaseType (IdentCat "Arg")), LSg,   0, [ Cat (IdentCat "Arg") ])
(ListType (BaseType (IdentCat "Arg")), LCons, 0, [ Cat (IdentCat "Arg") ])

instance Print [Arg] where
  prt 0 ((:[]) x1)  = prt 0 x1
  prt 0 ((:) x1 x2) = sep [ prt 0 x1, text ",", prt 0 x2 ]
```
