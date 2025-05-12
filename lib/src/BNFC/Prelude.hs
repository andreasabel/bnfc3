-- | Extension to the ''Prelude''.
module BNFC.Prelude
  ( module Prelude
  , module X
  , bnfcName
  , spanEnd
  , allItems
  , insertIf
  )
where

-- Keep in order!
-- By default, in alphabetical order.

-- (<&>) is also exported by Lens.Micro
-- import Data.Functor.Compat          ( (<&>) )

-- extra: export functions individually
-- import Data.List.Extra              ( trim )

-- containers: only export types and operators

import Control.Arrow as X ((&&&), (***))
import Control.Monad as X
import Control.Monad.Except as X (Except, ExceptT (..), MonadError (..), runExcept, runExceptT)
import Control.Monad.Extra as X (ifM, unlessM, whenM)
import Control.Monad.Identity as X (Identity (runIdentity))
import Control.Monad.RWS.Strict as X (RWST (..), evalRWST, runRWST)
import Control.Monad.Reader as X
  ( MonadReader (..)
  , Reader
  , ReaderT (..)
  , asks
  , mapReader
  , mapReaderT
  , runReader
  , runReaderT
  )
import Control.Monad.State as X
  ( MonadState (..)
  , State
  , StateT (..)
  , evalState
  , evalStateT
  , execStateT
  , gets
  , modify
  , runState
  )
import Control.Monad.Trans as X (MonadTrans (..), lift)
import Control.Monad.Trans.Control as X (MonadTransControl (..), liftThrough)
import Control.Monad.Trans.Except as X (except, withExcept)
import Control.Monad.Writer as X (MonadWriter (..), Writer, WriterT (..), runWriter)
import Data.Bifunctor as X
import Data.Bool as X (bool)
import Data.Char as X
import Data.Containers.ListUtils as X (nubOrd)
import Data.Either as X
import Data.Foldable as X (all, fold, foldl', toList)
import Data.Function as X (on)
import Data.Functor as X hiding (unzip)
import Data.List.Extra as X (snoc)
import Data.Map as X (Map)
import Data.Maybe as X
import Data.Semigroup as X (Semigroup (..))
import Data.Set as X (Set)
import Data.Set qualified as Set
import Data.String as X (IsString (..))
import Data.Text as X (Text, pack, unpack)
import Data.Tuple as X
import Lens.Micro as X hiding (both)
import Lens.Micro.Mtl as X
import System.FilePath as X
import Prelude hiding (exp)

import BNFC.Utils.Decoration as X
import BNFC.Utils.Function as X
import BNFC.Utils.Functor as X
import BNFC.Utils.List as X
import BNFC.Utils.List1 as X (List1, String1, inits, nonEmpty, tails, trim1, (<|), pattern (:|))
import BNFC.Utils.List2 as X (List2 (..))
import BNFC.Utils.Monad as X
import BNFC.Utils.Panic as X
import BNFC.Utils.Pretty as X
import BNFC.Utils.Singleton as X
import BNFC.Utils.Text as X (AsText (..), ToText (..), (<$?>))
import BNFC.Utils.Text1 as X hiding
  ( fromString
  , head
  , map
  , replace
  , reverse
  , singleton
  , toLower
  , toUpper
  )
import BNFC.Utils.Tuple as X
import BNFC.Version as X

-- * List utilities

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
  go yes _ rev_no [] = (yes, reverse rev_no)
  go yes rev_yes rev_no (x : xs)
    | p x = go yes (x : rev_yes) rev_no xs
    | otherwise = go xs [] (x : rev_yes ++ rev_no) xs

-- * Set utilities
insertIf :: Ord a => Bool -> a -> Set a -> Set a
insertIf b a s = if b then Set.insert a s else s

-- * Enum utilities
allItems :: (Bounded a, Enum a) => [a]
allItems = enumFrom minBound

-- * Global constants

-- | Name of the BNFC executable.
bnfcName :: String
bnfcName = "bnfc3"
