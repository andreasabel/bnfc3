-- BNFC 3
-- (C) 2021 Andreas Abel

-- | Tools to manipulate regular expressions.
module BNFC.Types.Regex where

import Data.List qualified as List
import Data.Set qualified as Set

import BNFC.Prelude
import BNFC.Utils.List1 qualified as List1
import BNFC.Utils.List2 qualified as List2

-- * Regular expressions

---------------------------------------------------------------------------

-- | Regular expressions are constructed over character classes.
--
--   Use smart constructors to ensure invariants.
data Regex
  = -- | Atomic regular expression.
    RChar CharClass
  | -- | Alternative/sum: List free of duplicates and @RAlt@.
    --   We use list instead of set to preserve the order given by the user.
    --   Empty list would mean empty language,
    --   but this is instead represented by the empty character class.
    RAlts (List2 Regex)
  | -- | Difference.
    --   Most lexer generators do not support difference in general,
    --   only at the level of character classes.
    --   LBNF has general difference, so it is represented here.
    RMinus Regex Regex
  | -- | Language of the empty word (empty sequence).
    REps
  | -- | Sequence/product.  List free of @RSeq@.
    --   Empty list is @eps@ (language of the empty word).
    RSeqs (List2 Regex)
  | -- | 0 or more repetitions.
    --   'Regex' isn't 'RStar', 'RPlus', 'ROpt', @'RAlts' []@ nor 'REps'.
    RStar Regex
  | -- | 1 or more repetitions.
    --   'Regex' isn't 'RStar', 'RPlus', 'ROpt', @'RAlts' []@ nor 'REps'.
    RPlus Regex
  | -- | 0 or 1 repetitions.
    --   'Regex' isn't 'RStar', 'RPlus', 'ROpt', @'RAlts' []@ nor 'REps'.
    ROpt Regex
  deriving (Eq, Ord, Show)

pattern REmpty :: Regex
pattern REmpty = RChar CEmpty

pattern RAlt :: Regex -> Regex -> Regex
pattern RAlt r1 r2 = RAlts (List2 r1 r2 [])

pattern RSeq :: Regex -> Regex -> Regex
pattern RSeq r1 r2 = RSeqs (List2 r1 r2 [])

-- | Check if a regular expression is nullable (accepts the empty string).
nullable :: Regex -> Bool
nullable = \case
  RChar _ -> False
  RMinus r1 r2 -> nullable r1 && not (nullable r2)
  RAlts rs -> any nullable rs
  RSeqs rs -> all nullable rs
  REps -> True
  RStar _ -> True
  RPlus r -> nullable r
  ROpt _ -> True

-- | Check if a regular expression matches at least one word.
--
--   For differences, this check may err on the positive side.
class Satisfiable a where
  satisfiable :: a -> Bool

instance Satisfiable Regex where
  satisfiable = \case
    RChar c -> satisfiable c
    RMinus r _ -> satisfiable r -- approximatively!
    RAlts rs -> any satisfiable rs
    RSeqs rs -> all satisfiable rs
    REps -> True
    RStar _ -> True
    RPlus r -> satisfiable r
    ROpt _ -> True

instance Satisfiable CharClass where
  satisfiable (CMinus c _) = satisfiable c -- approximatively!

instance Satisfiable CharClassUnion where
  satisfiable = \case
    CAny -> True
    CAlt cs -> not $ null cs

-- * Character classes

---------------------------------------------------------------------------

-- | Character classes are regular expressions that recognize
-- character sequences of length exactly one.  These are often
-- distinguished from arbitrary regular expressions in lexer
-- generators, e.g. in @alex@.
--
-- We represent character classes as a difference of unions of atomic
-- character classes.
--
-- Semantics: @⟦ CMinus ccYes ccNo ⟧ = ⟦ ccYes ⟧ \ ⟦ ccNo ⟧@
data CharClass = CMinus
  { ccYes :: CharClassUnion
  -- ^ Character in question must be in one of these character classes.
  , ccNo :: CharClassUnion
  -- ^ Character in question must not be in one of these character classes.
  --   Must be empty if 'ccYes' is empty.
  }
  deriving (Eq, Ord, Show)

pattern CEmpty :: CharClass
pattern CEmpty = CC CCEmpty

pattern CC :: CharClassUnion -> CharClass
pattern CC c = c `CMinus` CCEmpty

-- | Possibly overlapping union of character classes.
data CharClassUnion
  = -- | Any character, LBNF @char@.
    CAny
  | -- | Any of the given (≥0) alternatives.  List is free of duplicates.
    CAlt [CharClassAtom]
  deriving (Ord, Show)

instance Eq CharClassUnion where
  CAny == CAny = True
  CAlt cc1 == CAlt cc2 = Set.fromList cc1 == Set.fromList cc2
  CAny == CAlt {} = False
  CAlt {} == CAny = False

pattern CCEmpty :: CharClassUnion
pattern CCEmpty = CAlt []

-- | Atomic character class.
data CharClassAtom
  = -- | A single character.
    CChar Char
  | -- | @0-9@, LBNF @digit@.
    CDigit
  | -- | Lower case character, LBNF @lower@.
    CLower
  | -- | Upper case character, LBNF @upper@.
    CUpper
  deriving (Eq, Ord, Show)

-- | Union of character class unions.
instance Semigroup CharClassUnion where
  CAny <> _ = CAny
  _ <> CAny = CAny
  CAlt cs <> CAlt cs' = CAlt (cs <> cs')

instance Monoid CharClassUnion where
  mempty = CAlt []
  mappend = (<>)

-- * Smart constructor for regular expressions.

---------------------------------------------------------------------------

rChar :: Char -> Regex
rChar = RChar . cChar

-- | Simplifications included, but no distributivity.
rSeq :: Regex -> Regex -> Regex
rSeq = curry $ \case
  -- 0r = 0
  (REmpty, _) -> REmpty
  (_, REmpty) -> REmpty
  -- 1r = r
  (REps, r) -> r
  (r, REps) -> r
  -- r*r* = r*
  (RStar r1, RStar r2) | r1 == r2 -> RStar r1
  -- r?r* = r*r? = r*
  (ROpt r1, RStar r2) | r1 == r2 -> RStar r2
  (RStar r1, ROpt r2) | r1 == r2 -> RStar r1
  -- r+r* = r*r+ = r+
  (RPlus r1, RStar r2) | r1 == r2 -> RPlus r1
  (RStar r1, RPlus r2) | r1 == r2 -> RPlus r2
  -- r+r? = r?r+ = r+
  (RPlus r1, ROpt r2) | r1 == r2 -> RPlus r1
  (ROpt r1, RPlus r2) | r1 == r2 -> RPlus r2
  -- rr* = r*r = r+
  (r1, RStar r2) | r1 == r2 -> RPlus r2
  (RStar r1, r2) | r1 == r2 -> RPlus r1
  -- Associate
  (RSeqs r1, RSeqs r2) -> RSeqs $ r1 <> r2
  (r, RSeqs rs) -> RSeqs $ List2.cons r rs
  (RSeqs rs, r) -> RSeqs $ List2.snoc rs r
  -- general sequences
  (r1, r2) -> r1 `RSeq` r2

rSeqs :: [Regex] -> Regex
rSeqs = foldr rSeq REps

rAlt :: Regex -> Regex -> Regex
rAlt = curry $ \case
  -- 0 + r = r
  (REmpty, r) -> r
  (r, REmpty) -> r
  -- join character alternatives
  (RChar c1, RChar c2) -> cAlt c1 c2
  -- Associate to the left
  (RAlts r1, RAlts r2) -> RAlts $ List2.fromList $ nubOrd $ List2.toList r1 <> List2.toList r2
  (r, RAlts rs)
    | r `elem` rs -> RAlts rs
    | otherwise -> RAlts $ List2.cons r rs
  (RAlts rs, r)
    | r `elem` rs -> RAlts rs
    | otherwise -> RAlts $ List2.snoc rs r
  -- general alternatives
  (r1, r2)
    | r1 == r2 -> r1 -- idempotency, but not the general case
    | otherwise -> r1 `RAlt` r2

rAlts :: [Regex] -> Regex
rAlts = foldr rAlt REmpty

rMinus :: Regex -> Regex -> Regex
rMinus = curry $ \case
  -- 0 - r = 0
  (REmpty, _) -> REmpty
  -- r - 0 = r
  (r, REmpty) -> r
  -- join character alternatives
  (RChar c1, RChar c2) -> cMinus c1 c2
  -- remove subtracted elements
  (RAlts rs, RAlts ss) ->
    case List2.toList rs List.\\ List2.toList ss of
      [] -> REmpty
      rs' -> rAlts rs' `RMinus` RAlts ss
  (r, RAlts rs)
    | r `elem` rs -> REmpty
    | otherwise -> r `RMinus` RAlts rs
  -- r - r = 0
  (r1, r2)
    | r1 == r2 -> REmpty
    | otherwise -> r1 `RMinus` r2

rStar :: Regex -> Regex
rStar = \case
  REmpty -> REps
  REps -> REps
  ROpt r -> RStar r
  RStar r -> RStar r
  RPlus r -> RStar r
  r -> RStar r

rPlus :: Regex -> Regex
rPlus = \case
  REmpty -> REmpty
  REps -> REps
  ROpt r -> RStar r
  RStar r -> RStar r
  RPlus r -> RPlus r
  r -> RPlus r

rOpt :: Regex -> Regex
rOpt = \case
  REmpty -> REps
  REps -> REps
  RStar r -> RStar r
  RPlus r -> RStar r
  ROpt r -> ROpt r
  r -> ROpt r

-- | Disjunction of two character classes is either a character class again ('RChar')
-- or simply the disjunction ('RAlt').
--
-- @(p1 \ m1) ∪ (p2 \ m2) = (p1 ∪ p2) \ (m1 ∪ m2)@ if @p1 ⊥ m2@ and @p2 ⊥ m1@
cAlt :: CharClass -> CharClass -> Regex
cAlt c1@(CMinus p1 m1) c2@(CMinus p2 m2)
  | c1 == cAny || c2 == cAny = RChar cAny
  | p1 `ccuMinus` m2 == Right p1
  , p2 `ccuMinus` m1 == Right p2 =
      RChar $ either id CC $ (p1 <> p2) `ccuMinus` (m1 <> m2)
  | otherwise = RChar c1 `RAlt` RChar c2

-- | Disjunction of two character classes is either a character class again ('RChar')
-- or simply the disjunction ('RMinus').
--
-- @(p1 \ m1) \ (0 \ m2)  = p1 \ m1@
-- @(p1 \ m1) \ (p2 \ m2) = p1 \ (m1 ∪ p2)@  if @p1 \ m2 = p1@
cMinus :: CharClass -> CharClass -> Regex
cMinus c1@(CMinus p1 m1) c2@(CMinus p2 m2)
  | p2 == mempty = RChar c1
  | p1 `ccuMinus` m2 == Right p1 = RChar $ either id CC $ p1 `ccuMinus` (m1 <> p2)
  | otherwise = RChar c1 `RMinus` RChar c2

-- * Smart constructors for character classes.

---------------------------------------------------------------------------

-- | Match given characters.
cChar :: Char -> CharClass
cChar c = CC $ CAlt [CChar c]

-- | Match any of the given characters.
cAlts :: [Char] -> CharClass
cAlts cs = CC $ CAlt $ nubOrd $ map CChar cs

-- BNFC builtin character classes.

cDigit, cLower, cUpper, cLetter, cAny :: CharClass
cDigit = cAtom CDigit
cLower = cAtom CLower
cUpper = cAtom CUpper
cLetter = CC $ CAlt [CLower, CUpper]
cAny = CC CAny

-- Embeddings.

cAtom :: CharClassAtom -> CharClass
cAtom = CC . CAlt . singleton

-- | Smart constructor for @CharClass@ from difference..
--
-- Mutually reduce:  @(A - B) = (A \ B) - (B \ A)@
ccuMinus :: CharClassUnion -> CharClassUnion -> Either CharClass CharClassUnion
ccuMinus = curry $ \case
  (_, CAny) -> Right mempty
  (c1@CAny, c2)
    | c2 == mempty -> Right c1
    | otherwise -> Left $ c1 `CMinus` c2
  (CAlt cs1, CAlt cs2)
    | null cs1'
        || null cs2' ->
        Right $ CAlt cs1'
    | otherwise -> Left $ CAlt cs1' `CMinus` CAlt cs2'
   where
    cs1' = cs1 List.\\ cs2
    cs2' = cs2 List.\\ cs1

--------------------------------------------------------------------

onlyOneChar :: CharClassUnion -> Bool
onlyOneChar CAny = True
onlyOneChar (CAlt atoms) = length atoms == 1

isEmpty :: CharClassUnion -> Bool
isEmpty CAny = False
isEmpty (CAlt atoms) = null atoms

-- | Makes a regex for a line comment, starting by some characters, followed by any characters
-- until a line ending
mkRegComment :: String -> Regex
mkRegComment s = rSeqs [initial, after, end]
 where
  -- Matches the initial comment
  initial = rSeqs $ map rChar s
  -- Matches all but the line ending
  after = rStar $ RChar (CMinus (CAlt []) (CAlt [CChar '\n']))
  -- Matches an optional line ending. (Note, it could be EOF)
  end = rOpt $ rChar '\n'

-- -- | Create regex for multiline comments.
-- --
-- -- >>> debugPrint $ mkRegMultilineComment "<" ">"
-- -- '<'(char-'>')*'>'
-- --
-- -- >>> debugPrint $ mkRegMultilineComment "<!--" "-->"
-- -- {"<!--"}(char-'-')*'-'((char-'-')+'-')*'-'('-'|(char-["->"])(char-'-')*'-'((char-'-')+'-')*'-')*'>'
-- --
-- mkRegMultilineComment :: String -> String -> Reg
-- mkRegMultilineComment b []       = RSeqs b
-- mkRegMultilineComment b (a:rest) = simpReg $ RSeqs b `RSeq` fromStart
--   where
--   notA                       = RAny `RMinus` RChar a
--   goA                        = RStar notA `RSeq` RChar a
--   (fromStart, _, _)          = foldl f (goA, REps, []) rest
--   -- Build up automaton states Start, A, ...ys..., x, ...
--   f (fromStart, fromA, ys) x = (advance fromStart, advance fromA, x:ys)
--     where
--     advance from = (from `RSeq` RStar idle) `RSeq` RChar x
--     idle         = foldl1 RAlt $ concat
--       -- cannot advance, ...
--       [ [ RChar a              | a /= x, all (a ==) ys            ] -- but can stay
--       , [ RChar a `RSeq` fromA | a /= x, null ys || any (a /=) ys ] -- but can fall back to A
--       , [ (RAny `RMinus` RAlts [x,a]) `RSeq` fromStart            ] -- neither, need to restart
--       ]

-- | Create regex for multiline comments.
--
-- >>> debugPrint $ mkRegMultilineComment "<" ">"
-- '<'(char-'>')*'>'
--
-- >>> debugPrint $ mkRegMultilineComment "/*" "*/"
-- {"/*"}(char-'*')*'*'((char-["*/"])(char-'*')*'*'|'*')*'/'
--
-- >>> debugPrint $ mkRegMultilineComment "<!--" "-->"
-- {"<!--"}(char-'-')*'-'((char-'-')+'-')*'-'((char-["->"])(char-'-')*'-'((char-'-')+'-')*'-'|'-')*'>'
mkRegMultilineComment :: String -> String -> Regex
mkRegMultilineComment begin end = joinSteps (rSeqs (RChar . cChar <$> begin)) allSteps
 where
  -- This handles cases beyond comment terminators such as "*/" and "-->".
  -- In the general but unlikely case, a comment terminator may have
  -- non-trivial internal repetitions, like in "ananas".  While lexing
  -- "anananas", we need, after having seen "anana", fall back to state
  -- "ana", to correctly handle the rest "nas" of the input and recognize the
  -- comment terminator.

  -- See the Knuth-Morris-Pratt algorithm of complexity O(n+m) to recognize a
  -- keyword of length m in a text of length n.
  -- (Dragon book second edition section 3.4.5;
  -- Knuth/Morris/Pratt (J. Computing 1977),
  -- "Fast pattern matching on strings").

  -- The basic idea is to construct the regular expression to recognize
  -- a text not containing @end@ but ending in @end@ from this DFA:
  --
  -- \* DFA-states: the prefixes of @end@, formally @inits end@,
  --   written a(1..i) for @i <= length end@.
  --
  -- \* Primary transitions ("spine") take us from state a(1..i) (called @ys@)
  --   to a(1..i+1) (called @x:ys@), consuming character a(i+1) (called @x@).
  --
  -- \* Fallback transitions take us from state a(1..i) (@ys@) to some previous
  --   state a(1..j) with j <= i, consuming character @z@=a(j) (unless j=0).
  --   The main condition for fallbacks is a(i-j+2..i)=a(1..j-1) ("suffix = prefix"),
  --   because then we can append a(j) to our truncated history a(i-j+2..i)
  --   and end up in a(1..j).
  --   The secondary condition is that we are obliged to not fall back further
  --   than we must:  If consuming @z@ can get us to a(1..k) with k > j,
  --   we cannot fall back to a(1..j).
  --
  -- The final @Reg@ transitions along the spine also involve "idling" on a state,
  -- meaning transition sequences bringing us back to the same state.
  -- The list @steps@ will contain the "spine" transitions (a(1..i)->a(1..i+1))
  -- _including_ the idling.  The first entry in the list is the last transition
  -- computed so far.  @allSteps@ is then the complete @steps@ list, which can be
  -- joined by @RSeq@ (function @joinSteps@).
  --
  -- Remark:
  -- Note that the generated regex can be too big for lexers to handle.
  -- For the example @end == "ananas"@, ocamllex uses up ~30.000 of its
  -- 32.767 maximal automaton transitions, which prevents comments
  -- ending in "ananas" to be part of a ocamllex lexer definition in practice.
  -- The Haskell lexer generator Alex is slow as well on this example,
  -- although the produced lexer is unproblematic in the end.
  --
  -- Lexer generators _should_ be able to handle the regex we are producing here
  -- because the DFA has only O(n) states and O(n²) transitions where @n = length end@
  -- is the length of the comment terminator @end@.
  --
  -- It is just an awkward way to generate this DFA via the detour over a regex
  -- which in turn is dictated by the interface of lexer generators.
  -- The size of the regex tree seems to be O(n³)!?
  -- It would be much smaller as DAG (tree with sharing).
  -- Lexer generators often support regex definitions; we could make each entry
  -- in @steps@ a defined regex.  However, it is not clear whether this sharing
  -- is utilized in the regex → NFA construction in the lexer generators.
  joinSteps :: Regex -> [Regex] -> Regex
  joinSteps = foldr (flip RSeq)
  -- Transitions of the spine of the automaton, with last transition first in the list.
  allSteps :: [Regex]
  allSteps = fst $ foldl next ([], []) end

  -- @next (steps, ys) x@ calculates the next step,
  -- taking us from state @ys@ to state @x:ys@.
  next :: ([Regex], [Char]) -> Char -> ([Regex], [Char])
  next
    ( steps -- [r(i-1,i), ..., r(0,1)], empty if i == 0
      , ys -- [a(i),...,a(1)]        , empty if i == 0
      )
    x -- a(i+1)
      =
      (step : steps, x : ys)
     where
      -- step = r(i,i+1) is the regular expression to go to next state.
      -- We can idle on state a(1..i) and then take the transition to a(1..i+1).
      step :: Regex
      step = RStar idle `RSeq` RChar (cChar x)
      -- @idle@ presents all the possibilities to stay on the current state
      -- or fall back to a previous state and then again advance to the present state.
      -- We consider first the possibility to fall back to the start state a(1..0),
      -- and then the possibility to fall back to a(1..1), then, to a(1..2), etc.,
      -- until staying on a(1..i).
      -- We are obliged to stay as far advanced as possible, we can only fall
      -- father back if we cannot stay more upfront.
      -- Transitioning to state a(1..j) is possible if
      --   * the next character is not x (a(i+1)),
      --   * the next character is a(j),
      --   * the last j-1 characters we processed, a(i-j+2..j) are a(1..j-1),
      --   * we cannot transition to a(1..j+1), a(1..j+2), ..., a(1..i).
      idle :: Regex
      idle = foldl RAlt toStart $ map snd possibilities
       where
        -- List of possibilities to go back to a previous state upon
        -- the given character and how to return to the present state.
        -- We calculate the possibilities in order of:
        --   * staying on the current state
        --   * falling back one state
        --   * falling back two states
        --   * ...
        --   * falling back to the start.
        -- The reason is that falling back further than necessary is not allowed.
        possibilities :: [(Char, Regex)]
        possibilities = foldl addPoss [] (zip3 ys conds $ List1.toList $ inits steps)
        -- Fall back to the beginning and come back to the present state.
        toStart :: Regex
        toStart =
          joinSteps
            ( RChar (CC CAny)
                `RMinus` rAlts (RChar (cChar x) : map (RChar . cChar . fst) possibilities)
            )
            steps
        -- Adding a possiblity on top of the existing ones.
        addPoss :: [(Char, Regex)] -> (Char, Bool, [Regex]) -> [(Char, Regex)]
        addPoss
          poss -- List of possibilities (a(k),r) of falling back to a(k) and recovering to a(i) via r.
          (z, cond, stepss) -- Investigating possibility to fall back to a(1..j) where cond says this is in principle
          -- possible if we read @z@, not @x@, and none of the previous possibilities.
          -- @steps@ brings us back to the current state (after falling back).
            | cond, z `notElem` exclude = (z, joinSteps (RChar (cChar z)) stepss) : poss
            | otherwise = poss
           where
            -- To fall back with @z@, we need to exclude the possibility of
            -- advancing (via character @x@) and falling back less.
            exclude :: [Char]
            exclude = x : map fst poss
        -- Conditions of whether a fallback is in principle possible,
        -- starting with the state we have been in previously, ending in the first state.
        -- If we are in state a(1..i), the possibility of falling back to a(1..j)
        -- is constrained on a(1..j-1) = a(i-j+2..i).
        conds :: [Bool]
        conds = zipWith (==) (List1.tail $ List1.reverse $ inits ys) (List1.tail $ tails ys)
