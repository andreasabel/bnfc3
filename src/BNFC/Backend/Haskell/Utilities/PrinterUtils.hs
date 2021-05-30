{-# LANGUAGE OverloadedStrings #-}

-- | Utilies for the Haskell pretty printer.

module BNFC.Backend.Haskell.Utilities.PrinterUtils where

import BNFC.CF
import BNFC.Prelude

import BNFC.Types.Position

import           Data.Char
import           Data.List (foldl', intersperse, sortBy)
import           Data.Maybe
import qualified Data.Map    as Map
import           Data.String (fromString)

import Prettyprinter

-- | process AST rules before generating the Pretty Printer.

-- Process AST rules
---------------------------------------------------------------------------

processRules :: [String]
                -> ASTRulesAP
                -> [(Type, [(Label, ([Type], Map Integer ARHS))])]
processRules fNames rules = sorted
  where
    -- filtered AST rules.
    filteredRules =
      Map.filter (\a -> Map.size a /= 0) $ Map.map (filterLabels' fNames) rules

    -- filtered AST rules list.
    filteredList ::
      [(Type, [(Label, ([Type], Map Integer (WithPosition ARHS)))])]
    filteredList = (\(t,m) -> (t, Map.toList m)) <$> Map.toList filteredRules

    -- get position of first rhs associate a rule.
    minRhsPos :: (Type, [(Label, ([Type], Map Integer (WithPosition ARHS)))])
                  -> Position
    minRhsPos (_,l) = minimum $ wpPos <$> concatMap ( \(_,(_,m)) -> Map.elems m ) l

    -- list sorted according to order categories are declaired in the .cf file.
    sorted = (removePosition . snd)
              <$>
              sortBy (compare `on` fst) withMinPos

    -- remove position from ARHS.
    removePosition :: (Type, [(Label, ([Type], Map Integer (WithPosition ARHS)))])
      -> (Type, [(Label, ([Type], Map Integer ARHS))])
    removePosition (t,l) =
      (t, ( \(la,(ts,m)) -> (la,(ts, Map.map (\(WithPosition _ arhs) -> arhs) m )) ) <$> l)

    -- associate first rhs position to each category (type).
    withMinPos ::
      [(Position, (Type, [(Label, ([Type], Map Integer (WithPosition ARHS)))]))]
    withMinPos = zip (minRhsPos <$> filteredList) filteredList

---------------------------------------------------------------------------

-- list of category names in the grammar.
cats :: [Type] -> [String]
cats types = ("Cat" ++ ) . printTypeName <$> types

cats' :: [Cat] -> [String]
cats' cs = ("Cat" ++ ) . printCatName <$> cs

listcats :: [Type] -> [String]
listcats types = ( ++ "List") . printTypeName <$> types

listcats' :: [Cat] -> [String]
listcats' cs = ( ++ "List") . printCatName <$> cs

-- list of user defined token names in the grammar.
tokens :: LBNF -> [String]
tokens lbnf = ("Tok" ++ ) . toList <$> Map.keys (_lbnfTokenDefs lbnf)

-- list of kewords used in the grammar
keywords :: LBNF -> [String]
keywords lbnf = toList . theKeyword <$> Map.keys (_lbnfKeywords lbnf)

-- Grammar literal.
data Literal
  = LitChar
  | LitString
  | LitInteger
  | LitDouble

literalDoc :: Doc ()
literalDoc = hang 2 $ vsep
  [ "data Literal"
  , "= LitChar"
  , "| LitString"
  , "| LitInteger"
  , "| LitDouble" ]

tokenDoc :: [String] -> Doc ()
tokenDoc tkns = hang 2 $ vsep $ "data Token " : constructors
  where
    constructors = zipWith (\a b -> fromString $ a ++ b) ("= " : repeat "| ") tkns

catDoc :: [String] -> Doc ()
catDoc categories = hang 2 $ vsep $ "data Category " : constructors
  where
    constructors = zipWith (\a b -> fromString $ a ++ b) ("= " : repeat "| ") categories

-- TODO
listcatDoc :: [String] -> Doc ()
listcatDoc lstcts = hang 2 $ vsep $ "data ListCat " : constructors
  where
    constructors = zipWith (\a b -> fromString $ a ++ b) ("= " : repeat "| ") lstcts

annDoc :: Doc ()
annDoc = hang 2 $ vsep
  [ "data Ann"
  , "= Keyword"
  , "| Literal Literal"
  , "| Token Token"
  , "| Category Category"
  , "| ListCat ListCat" ]

-- | Annotate keywords with Magenta color.
annotateKeyword :: Doc ()
annotateKeyword = vsep
  [ "keyword :: Doc Ann -> Doc Ann"
  , "keyword = annotate Keyword" ]

-- | Annotate literals with Cyan color.
annotateLiteral :: Doc ()
annotateLiteral = vsep
  [ "literal :: Literal -> Doc Ann -> Doc Ann"
  , "literal lit = annotate (Literal lit) " ]

-- | Annotate tokens with Green color.
annotateToken :: Doc ()
annotateToken = vsep
  [ "token :: Token -> Doc Ann -> Doc Ann"
  , "token tkn = annotate (Token tkn)" ]

annotateCategory :: Doc ()
annotateCategory = vsep
  [ "category :: Category -> Doc Ann -> Doc Ann"
  , "category ct = annotate (Category ct)" ]

annotateListCategory :: Doc ()
annotateListCategory = vsep
  [ "listcat :: Category -> Doc Ann -> Doc Ann"
  , "listcat ct = annotate (ListCat ct)" ]

printAnn :: [String] -> [String] -> [String] -> Doc ()
printAnn tkns cts lstcts = (vsep . intersperse emptyDoc) $
   docs ++ [annDoc
  , annotateKeyword, annotateLiteral, annotateToken
  , annotateCategory, annotateListCategory
  , annToAnsiStyle ]
  where
    tokensDoc = if null tkns then Nothing else Just $ tokenDoc tkns
    catsDoc   = if null cts then Nothing else Just $ catDoc cts
    listcatsDoc = if null lstcts then Nothing else Just $ listcatDoc lstcts
    docs      = literalDoc : catMaybes [tokensDoc, catsDoc, listcatsDoc]

parseCat :: Cat -> Doc ()
parseCat = fromString . avoidReservedWords . printCatName

parseType :: Type -> Doc ()
parseType = fromString . avoidReservedWords . printTypeName

parseTokenName :: CatName -> Doc ()
parseTokenName tName = fromString $ avoidReservedWords $ toList tName

-- | Haskell's reserved words.

hsReservedWords :: [String]
hsReservedWords =
    [ "as"
    , "case"
    , "class"
    , "data"
    , "default"
    , "deriving"
    , "do"
    , "else"
    , "family"
    , "forall"
    , "foreign"
    , "hiding"
    , "if"
    , "import"
    , "in"
    , "infix"
    , "infixl"
    , "infixr"
    , "instance"
    , "let"
    , "mdo"
    , "module"
    , "newtype"
    , "of"
    , "pattern"
    , "proc"
    , "qualified"
    , "rec"
    , "then"
    , "type"
    , "where"
    ]

-- | Modifier to avoid clashes in definition.

avoidReservedWords :: String -> String
avoidReservedWords  x
  | x `elem` hsReservedWords = x ++ "'"
  | otherwise                = x

avoidReservedWords1 :: String1 -> String
avoidReservedWords1 = avoidReservedWords . toList

fstCharUpper :: String -> String
fstCharUpper (x:xs) =
  if isUpper x then x : xs else toUpper x : xs
fstCharUpper [] = panic "Name string is empty"

fstCharUpperDoc :: String -> Doc ()
fstCharUpperDoc = fromString . fstCharUpper

fstCharLower :: String -> String
fstCharLower (x:xs) =
  if isLower x then x : xs else toLower x : xs
fstCharLower [] = panic "Name string is empty"

charToString :: Char -> String
charToString c = [c]

-- | Make a variable name for a category.

catToVarName :: Cat -> String
catToVarName = avoidReservedWords . toVarName
  where
    toVarName :: Cat -> String
    toVarName = \case
      (Cat bc) -> case bc of
        (BuiltinCat b)  -> builtinToVar b
        (IdentCat _)    -> "x"
        (TokenCat name) -> fstCharLower $ toList name
        (BaseCat name)  -> fstCharLower $ toList name
      (ListCat c) -> fstCharLower $ printCatName c ++ "s"
      (CoerceCat name _) -> fstCharLower $ toList name
    builtinToVar :: BuiltinCat -> String
    builtinToVar = \case
      BChar    -> "c"
      BDouble  -> "d"
      BInteger -> "n"
      BString  -> "str"

-- Turn (non-terminal) items into indexed variables.
indexVars :: [Item' String1] -> [(String, Integer)]
indexVars arhs = reverse $ removeIndexes withIndex
  where
    items :: [(Bool, String, Integer)]
    items = itemToVar <$> arhs
    withIndex = foldl' f (Map.empty, []) items
      where
        f :: (Map String Integer, [(String, Integer)])
              -> (Bool, String, Integer)
              -> (Map String Integer, [(String, Integer)])
        f b (nt, s, i) =
          if nt
          then ( m, (s, i) : snd b )
          else ( m, (s ++ occ, i) : snd b )
          where
            m = Map.alter (Just . maybe 1 (+1)) s (fst b)
            occ = show $ fromJust $ Map.lookup s m

    itemToVar :: Item' String1 -> (Bool, String, Integer)
    itemToVar (Terminal  s1)       = (True, '"' : avoidReservedWords1 s1 ++ ['"'], 0)
    itemToVar (NTerminal category) = (False, catToVarName category, getCatPrec category)

    nTerminals :: [String]
    nTerminals =  (\(_,s,_) -> s) <$> filter (\(b,_,_) -> not b) items

    -- remove index from singletons.
    removeIndexes :: (Map String Integer, [(String, Integer)])
                     -> [(String, Integer)]
    removeIndexes (m,l) =
      if null singletons
      then l
      else foldl' removeIndex l singletons
      where
        -- singletons that are non-terminal.
        singletons = filter (`elem` nTerminals) (Map.keys $ Map.filter (== 1) m)

    removeIndex :: [(String, Integer)] -> String -> [(String, Integer)]
    removeIndex vars arg =
      (\(s,i) -> if s == (arg ++ "1") then (init s, i) else (s,i)) <$> vars

annotations :: [Item' String1] -> [String]
annotations items = ann <$> items
  where
    ann :: Item' String1 -> String
    ann (Terminal _) = "keyword"
    ann (NTerminal category) = case category of
      (Cat bc) -> case bc of
        (BuiltinCat b) ->
          "literal " ++ "Lit" ++ toList (printBuiltinCat b)
        (IdentCat i) ->
          "token " ++ "Tok" ++ toList (printIdentCat i)
        (TokenCat c) ->
          "token " ++ "Tok" ++ avoidReservedWords (toList c)
        (BaseCat c) ->
          "category " ++ "Cat" ++ avoidReservedWords (toList c)
      (ListCat c) ->
        "listcat " ++ avoidReservedWords (printCatName c) ++ "List"
      (CoerceCat c _) ->
        "category " ++ "Cat" ++ avoidReservedWords (toList c)

annToAnsiStyle :: Doc ()
annToAnsiStyle = vsep $
  [ "annToAnsiStyle :: Doc Ann -> Doc AnsiStyle"
  , hang 2 $ vsep
    [ "annToAnsiStyle = annToColor"
    , "where"
    , "annToColor :: Ann -> AnsiStyle"
    , "annToColor Keyword = color Magenta"
    , "annToColor (Literal _) = color Cyan"
    , "annToColor (Token _) = color Green"
    , "annToColor (Category _) = color Yellow"
    , "annToColor (ListCat _) = color Yellow"
    ]
  ]
