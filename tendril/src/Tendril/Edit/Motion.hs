{-# LANGUAGE StrictData #-}

-- | Cursor motions (DESIGN.md §5.4): where each takes the cursor in a
-- buffer. A motion moves between cluster boundaries, and reads only the
-- text it moves over and the line it is on (D34).
module Tendril.Edit.Motion
  ( Motion (..),
    Target (..),
    target,
    onFirstLine,
    onLastLine,
  )
where

import Data.Char (isAlphaNum)
import Data.Text qualified as T
import Tendril.Text.Buffer
  ( Buffer,
    clusterEnd,
    clustersBefore,
    clustersFrom,
    extent,
    floorBoundary,
    lineEnd,
    lineStart,
  )
import Tendril.Text.Units (Offset, Unit (..), fromOffset, offset)

-- | A place to move the cursor to, from where it is.
data Motion
  = -- | One cluster back.
    PrevCluster
  | -- | One cluster on.
    NextCluster
  | -- | Back to the start of a word: over any clusters that are not a word's,
    -- then over a word's. A word's cluster starts with a letter or a digit.
    PrevWord
  | -- | On to the end of a word, as 'PrevWord' goes back.
    NextWord
  | -- | The start of the cursor's line.
    LineStart
  | -- | The end of the cursor's line, before its line feed.
    LineEnd
  | -- | The line above, as many clusters into it as the goal column, or its
    -- end if it is shorter. On the first line, nowhere.
    LineUp
  | -- | The line below, as 'LineUp' goes above. On the last line, nowhere.
    LineDown
  | -- | The start of the buffer.
    BufferStart
  | -- | The end of the buffer.
    BufferEnd
  deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | Where a motion lands, and the goal column it leaves.
data Target = Target
  { -- | The cursor's new place, a cluster boundary.
    position :: Offset 'CodePoint,
    -- | For 'LineUp' and 'LineDown', the column they aimed at, in clusters
    -- from the start of a line, which the next vertical motion aims at too:
    -- so a run of them passes a short line and comes back to the column it
    -- started from. On the first line or the last, where they do not move,
    -- the goal they were given. 'Nothing' after any other motion.
    goal :: Maybe Word
  }
  deriving stock (Eq, Show)

-- | Where a motion takes a cursor at a cluster boundary, given the goal
-- column the last motion left.
--
-- >>> (target "ab cd" Nothing (offset 5) PrevWord).position
-- Offset 3
-- >>> (target "abc\nd\nefg" Nothing (offset 2) LineDown).position
-- Offset 5
-- >>> (target "abc\nd\nefg" (Just 2) (offset 5) LineDown).position
-- Offset 8
target :: Buffer -> Maybe Word -> Offset 'CodePoint -> Motion -> Target
target b goal x = \case
  PrevCluster -> Target (maybe x fst (listToMaybe (clustersBefore b x))) Nothing
  NextCluster -> Target (maybe x clusterEnd (listToMaybe (clustersFrom b x))) Nothing
  PrevWord ->
    let rest = dropWhile (not . isWord) (clustersBefore b x)
     in Target (maybe (offset 0) fst (viaNonEmpty last (takeWhile isWord rest))) Nothing
  NextWord ->
    let rest = dropWhile isWord (dropWhile (not . isWord) (clustersFrom b x))
     in Target (maybe (extent b) fst (listToMaybe rest)) Nothing
  LineStart -> Target (lineStart b x) Nothing
  LineEnd -> Target (floorBoundary b (lineEnd b x)) Nothing
  -- The guards are 'onFirstLine' and 'onLastLine', with the line's start
  -- and end kept for the move (a property holds them together).
  LineUp
    | start == offset 0 -> Target x goal
    | otherwise -> vertical (lineStart b (before start))
  LineDown
    | here == extent b -> Target x goal
    | otherwise -> vertical (after here)
  BufferStart -> Target (offset 0) Nothing
  BufferEnd -> Target (extent b) Nothing
  where
    start = lineStart b x
    here = lineEnd b x
    -- The column is forced before it is kept, so the goal holds a number,
    -- not a thunk that holds this buffer. Where a vertical motion does not
    -- move, it keeps the goal it was given: the cursor stays, so the next
    -- one finds the same column, and a long line is not counted for
    -- nothing.
    vertical s = let !c = column in Target (atColumn s) (Just c)
    column = fromMaybe (fromIntegral (length (takeWhile ((< x) . fst) (clustersFrom b start)))) goal
    -- The cluster @column@ clusters into the line that starts here, or the
    -- line's end.
    atColumn s =
      let e = floorBoundary b (lineEnd b s)
          starts = takeWhile (< e) (map fst (clustersFrom b s))
       in fromMaybe e (starts !!? fromIntegral column)
    before o = offset (fromOffset o - 1)
    after o = offset (fromOffset o + 1)

-- | Whether a position is on the text's first line, where 'LineUp' does not
-- move.
--
-- >>> onFirstLine "ab\ncd" (offset 2)
-- True
-- >>> onFirstLine "ab\ncd" (offset 3)
-- False
onFirstLine :: Buffer -> Offset 'CodePoint -> Bool
onFirstLine b x = lineStart b x == offset 0

-- | Whether a position is on the text's last line, where 'LineDown' does not
-- move.
--
-- >>> onLastLine "ab\ncd" (offset 2)
-- False
-- >>> onLastLine "ab\ncd" (offset 3)
-- True
onLastLine :: Buffer -> Offset 'CodePoint -> Bool
onLastLine b x = lineEnd b x == extent b

-- | Whether a cluster is part of a word: it starts with a letter or a digit.
isWord :: (Offset 'CodePoint, Text) -> Bool
isWord = maybe False (isAlphaNum . fst) . T.uncons . snd
