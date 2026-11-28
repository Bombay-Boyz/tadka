{-# LANGUAGE OverloadedStrings #-}

-- | A line index over a piece of text, built once.
--
-- Answering \"which line and column is character offset @n@\", or \"what are
-- lines @a@ to @b@\", straight from a 'Text' costs a pass over the text every
-- time. For one diagnostic that is fine; for a compiler reporting thousands of
-- findings against one large file, or a language server re-rendering on every
-- keystroke, it is quadratic. A 'LineIndex' pays once at construction (one
-- pass for the line starts) and then answers 'locate' by binary search and
-- line lookups by array index.
--
-- Offsets and columns count code points, the unit the rest of @tadka@ uses.
--
-- No compatibility guarantee.
module Tadka.Internal.LineIndex
  ( LineIndex
  , mkLineIndex
  , indexLength
  , indexLineCount
  , lineTextRaw
  , lineStartOffset
  , locateOffset
  ) where

import           Data.Array         (Array, listArray, (!))
import           Data.Array.Unboxed (UArray)
import qualified Data.Array.Unboxed as U
import           Data.List          (scanl')
import           Data.Text          (Text)
import qualified Data.Text          as T

-- | The line structure of a text. The lines themselves are lazy slices of the
-- original text: building the index does not copy them, and a line nobody asks
-- for costs nothing beyond its entry in the array.
data LineIndex = LineIndex
  { liLength :: !Int                 -- ^ length of the whole text in code points
  , liCount  :: !Int                 -- ^ number of lines (at least 1)
  , liStarts :: !(UArray Int Int)    -- ^ code-point offset of each line's first character
  , liLines  :: Array Int Text       -- ^ each line, without its @\\n@ (a trailing @\\r@ is kept)
  }

-- | Index a text. A text that ends with a newline has a final, empty line, and
-- the empty text has one empty line, so the index always has at least one line.
mkLineIndex :: Text -> LineIndex
mkLineIndex txt = LineIndex
  { liLength = total
  , liCount  = n
  , liStarts = U.listArray (0, n - 1) starts
  , liLines  = listArray (0, n - 1) ls
  }
  where
    ls     = T.splitOn "\n" txt                            -- never empty
    n      = length ls
    starts = scanl' (\acc l -> acc + T.length l + 1) 0 ls  -- one newline per line
    total  = T.length txt

-- | Length of the text in code points.
indexLength :: LineIndex -> Int
indexLength = liLength

-- | Number of lines, at least 1.
indexLineCount :: LineIndex -> Int
indexLineCount = liCount

-- | The text of line @n@ (1-based), without its @\\n@ and with any @\\r@ kept;
-- 'Nothing' if there is no such line.
lineTextRaw :: LineIndex -> Int -> Maybe Text
lineTextRaw ix n
  | n < 1 || n > liCount ix = Nothing
  | otherwise               = Just (liLines ix ! (n - 1))

-- | The code-point offset at which line @n@ (1-based) starts; 'Nothing' if
-- there is no such line.
lineStartOffset :: LineIndex -> Int -> Maybe Int
lineStartOffset ix n
  | n < 1 || n > liCount ix = Nothing
  | otherwise               = Just (liStarts ix U.! (n - 1))

-- | The 1-based line and column of a code-point offset, by binary search over
-- the line starts. An offset outside the text is clamped to it.
locateOffset :: LineIndex -> Int -> (Int, Int)
locateOffset ix off0 = (line + 1, off - liStarts ix U.! line + 1)
  where
    off  = max 0 (min (liLength ix) off0)
    line = search 0 (liCount ix - 1)

    -- The greatest line whose start is at or before the offset.
    search lo hi
      | lo >= hi  = lo
      | otherwise =
          let mid = (lo + hi + 1) `div` 2
          in if liStarts ix U.! mid <= off then search mid hi else search lo (mid - 1)
