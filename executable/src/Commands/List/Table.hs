module Commands.List.Table where

import BNFC.Prelude
import Data.List (intersperse)
import Data.Text qualified as Text

type TableRow = [Text]

data Table = Table
  { rows :: [TableRow]
  , rowWidth :: [Int]
  }

addColSep :: Text -> Table -> Table
addColSep sep (Table trows twidths) =
  Table {rows, rowWidth}
 where
  rows = map (intersperse sep) trows
  rowWidth = intersperse (Text.length sep) twidths

addRowSep :: Text -> [Text] -> [Text]
addRowSep sep rows = intersperse sepLine rows
 where
  maxLen = maximum $ map Text.length rows
  times = case maxLen `divMod` (Text.length sep) of
    (n, 0) -> n
    (n, _) -> n + 1
  sepLine = Text.replicate times sep

fromRows :: [TableRow] -> Table
fromRows = foldr addRow emptyTable

linearizeTable :: Table -> [Text]
linearizeTable (Table rows widths) = map (mconcat . zipWith pad widths) rows

emptyTable :: Table
emptyTable = Table {rows = [], rowWidth = []}

addRow :: TableRow -> Table -> Table
addRow row (Table trows twidths) =
  Table
    { rows = row : trows
    , rowWidth = zipWith max (twidths ++ repeat 0) (map Text.length row)
    }

pad :: Int -> Text -> Text
pad width text = text <> Text.replicate (width - Text.length text) " "
