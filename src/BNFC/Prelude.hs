-- | Extension to the ''Prelude''.

module BNFC.Prelude
  ( module BNFC.Prelude
  , module X
  )
  where

-- Keep in order!
-- By default, in alphabetical order.

import Prelude                      as X hiding (exp, head, tail)

import BNFC.Utils.Decoration        as X
import BNFC.Utils.Function          as X
import BNFC.Utils.List              as X
import BNFC.Utils.List1             as X ( List1, pattern (:|), (<|), nonEmpty, inits, tails, String1, trim1 )
import BNFC.Utils.List2             as X ( List2(..) )
import BNFC.Utils.Singleton         as X
import BNFC.Utils.Panic             as X
import BNFC.Utils.Pretty            as X

import Control.Monad                as X
import Control.Monad.Extra          as X ( ifM, whenM, unlessM )
import Control.Monad.Except         as X ( MonadError(..), Except, runExcept, ExceptT(..), runExceptT )
import Control.Monad.Trans.Except   as X ( except, withExcept )
import Control.Monad.Reader         as X ( MonadReader(..), asks, ReaderT(..), mapReaderT, runReaderT )
import Control.Monad.State          as X ( MonadState(..), gets, modify, State, evalState, StateT(..), evalStateT, execStateT )
import Control.Monad.Trans          as X ( MonadTrans(..), lift )
import Control.Monad.Trans.Control  as X ( MonadTransControl(..), liftThrough )
import Control.Monad.Writer         as X ( MonadWriter(..), WriterT(..), Writer, runWriter )

import Data.Bifunctor               as X
import Data.Char                    as X
import Data.Containers.ListUtils    as X ( nubOrd )
import Data.Either                  as X
import Data.Foldable                as X ( fold, toList )
import Data.Function                as X ( on )
import Data.Functor                 as X hiding ( unzip )
-- (<&>) is also exported by Lens.Micro
-- import Data.Functor.Compat          ( (<&>) )
import Data.Maybe                   as X
import Data.Semigroup               as X ( Semigroup(..) )
import Data.String                  as X ( IsString(..) )
import Data.Tuple                   as X

-- extra: export functions individually
-- import Data.List.Extra              ( trim )

-- containers: only export types and operators
import Data.Map                     as X ( Map )
import Data.Set                     as X ( Set )

import System.FilePath              as X

import Lens.Micro                   as X
import Lens.Micro.Mtl               as X

-- * List utilities

headWithDefault :: a -> [a] -> a
headWithDefault a []    = a
headWithDefault _ (a:_) = a

tailWithDefault :: [a] -> [a] -> [a]
tailWithDefault as [] = as
tailWithDefault _  as = as

-- Note: there is also spanEnd in Data.List.Extra, but this implementation
-- seems more efficient.

-- | @spanEnd p l == reverse (span p (reverse l))@.
--
-- Invariant: @l == front ++ end where (end, front) = spanEnd p l@
--
-- (From package ghc, module Util.)
spanEnd :: (a -> Bool) -> [a] -> ([a], [a])
spanEnd p l = go l [] [] l
  where
  go yes _        rev_no [] = (yes, reverse rev_no)
  go yes rev_yes  rev_no (x:xs)
    | p x       = go yes (x : rev_yes) rev_no                  xs
    | otherwise = go xs  []            (x : rev_yes ++ rev_no) xs

-- * Monad utilities

forMM_ :: (Monad m, Foldable t) => m (t a) -> (a -> m ()) -> m ()
forMM_ m f = mapM_ f =<< m

-- * Global constants

-- | Name of the BNFC executable.

bnfc :: String
bnfc = "bnfc3"
