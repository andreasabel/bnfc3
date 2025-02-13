{-# LANGUAGE AllowAmbiguousTypes #-}

-- | Module for creating enumerable command-line options, that is, an option that only accepts
-- one of some specific values.
--
-- Let's suppose we want to add an option @--log-level [LEVEL]@ where @LEVEL@ can be one of
-- @info@, @log@, or @trace@. Here is how you do it:
--
-- 1. Create the data type: @data LogLevel = Info | Log | Trace deriving (Enum, Bounded)@.
--    It is critically important to derive `Enum` and `Bounded` (or, implement them correctly),
--    to get step 2b. below to work.
--
-- 2. Get a @Show@ and @Read@ instance.
--   2a. If you are happy with the result of deriving, just @derive (Show, Read)@
--   2b. More often than not, you would want a custom instance. Just implement `Show` manually:
-- @
-- instance Show LogLevel where
--   show Info  = "info"
--   show Log   = "log"
--   show Trace = "trace"
-- @
--       Then, feel free to auto-generate the @Read@ instance by the given functions:
-- @
-- instance Read LogLevel where
--   readsPrec = genReadsPrec -- old-style ReadS reader
--   readPrec  = genReadPrec  -- new-style ReadP reader
-- @
--
-- 3. Create your option!
--    @optparse-applicative@'s @option@ type takes a @ReadM t@. You can get an instance of that for
--    your type using `withRead`, so instead of `strOption`, you would have @option withRead@.
--    As a shorthand, you can also use @readOption@, which is simply @option withRead@. Default
--    values with `value` works as expected, and the error message for incorrect options includes
--    all possible options.
--
-- 4. Create a helpful info message :)
--    Using @allOptions@, you get a comma-separated list of all options, so you can make a help
--    message like @"The log level. One of " <> allOptions \@LogLevel@
module BNFC.Backend.Common.EnumOption where

import BNFC.Prelude
import Data.List (intersperse)
import Data.Map qualified as Map
import Options.Applicative
import Text.ParserCombinators.ReadP (choice, string)
import Text.Read (ReadPrec, lift, readMaybe)

-- | Generate a @readsPrec@ based on the `Show` instance of this data type.
--
-- Suggested use:
-- @
-- instance Read a where
--   readsPrec = genReadsPrec
-- @
genReadsPrec :: forall a. (Bounded a, Enum a, Show a) => Int -> ReadS a
genReadsPrec _ s = maybe [] ((: []) . (,"")) $ Map.lookup s items
 where
  items = Map.fromList (map (\x -> (show x, x)) allItems)

-- | Generate a @readPrec@ based on the `Show` instance of this data type.
--
-- Suggested use:
-- @
-- instance Read a where
--   readPrec = genReadsPrec
-- @
genReadPrec :: forall a. (Bounded a, Enum a, Show a) => ReadPrec a
genReadPrec = Text.Read.lift . choice $ (map (\x -> string (show x) >> pure x) allItems)

-- | A `ReadM a` for a data type @a@ which is `Bounded`, `Enum`, `Read` and `Show`. Parses the
-- string using the `Read` instance, and includes the `Show` result for each option in the error
-- message.
withRead :: forall a. (Bounded a, Enum a, Read a, Show a) => ReadM a
withRead = (readMaybe <$> str) >>= maybe (readerError ("must be one of " <> allOptions @a)) return

-- | An option which uses the `Read` instance of a `Bounded`, `Enum`, `Read`, and `Show` data type.
-- @readOption = option withRead@
readOption :: forall a. (Bounded a, Enum a, Read a, Show a) => Mod OptionFields a -> Parser a
readOption = option withRead

-- | Gets a comma-separated string with all available options in the data type.
allOptions :: forall a. (Bounded a, Enum a, Show a) => String
allOptions = concat . intersperse ", " . map show $ allItems @a
