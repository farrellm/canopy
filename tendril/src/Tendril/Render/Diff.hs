{-# LANGUAGE StrictData #-}

-- | What a frame changes (DESIGN.md §5.6): the window of a grid the host's
-- screen has room for, and the cells of that window that differ from the
-- window drawn before it. "Tendril.Term.Output" turns the changes into VT.
--
-- The live region is never taller than the screen. A grid taller than it is
-- shown through a window as high as the screen, holding the cursor's row
-- and as much of a box below it as fits, which moves only as far as the
-- cursor and that box need or a grid that shrank fills it ('scroll').
module Tendril.Render.Diff
  ( -- * Windows
    scroll,

    -- * Changes
    Change (..),
    changes,
  )
where

import Data.Sequence qualified as Seq
import Tendril.Render.Grid (Cell (..), Glyph (..), Grid, GridPos (..), trailingBlanks)
import Tendril.Text.Units (Offset, Unit (..), fromOffset, offset)
import Tendril.Text.Width (peakWidth)

-- $setup
-- >>> import Tendril.Render.Grid (grid, reaching, rowText)
-- >>> import Tendril.Text.Width (WidthMode (..))
-- >>> import Tendril.Render.Style (plain)
-- >>> let row t = [Cell (Narrow (one c)) plain | c <- toString (t :: Text)]

-- | The first row of the window that a screen this many rows high (at least
-- one) shows of a grid, given the first row of the window it showed before:
-- moved only as far as the cursor needs to be in it with the rows below it
-- that the grid reaches (a menu), as many as fit with the cursor's, and
-- then up as far as the grid needs to fill it, so a grid that shrank shows
-- no room below its last row while rows above are hidden.
--
-- >>> let g = grid Clusters (offset 1) (replicate 10 []) (Just (GridPos 7 (offset 0)))
-- >>> [scroll 4 top g | top <- [0, 5, 6, 9]]
-- [4,5,6,6]
-- >>> [scroll 4 top (reaching 2 g) | top <- [0, 5, 6, 9]]
-- [6,6,6,6]
-- >>> [scroll 2 top (reaching 2 g) | top <- [0, 9]]
-- [7,7]
scroll :: Word -> Word -> Grid -> Word
scroll height top g = min reaches (n - min h n)
  where
    n = fromIntegral (Seq.length g.rows)
    h = max 1 height
    reaches = case g.cursor of
      Just p
        | p.row < top -> p.row
        | bottom p - top >= h -> bottom p + 1 - h
      _ -> top
    -- The last row to show with the cursor's.
    bottom p = p.row + min g.reach (h - 1)

-- | Cells to draw: from a column of a row of the window, its cells in
-- order, and then, if 'erase', the rest of the row erased in the plain
-- style. A change never starts on a wide glyph's tail or ends between a
-- wide glyph and its tail, and erases only when its cells end before the
-- last column, so never after a pending wrap (it may erase the last column
-- itself, from a cursor moved there).
data Change = Change
  { -- | The row, from the window's first.
    row :: Word,
    -- | The column of its first cell.
    col :: Offset 'Column,
    -- | The cells, a wide glyph with its tail.
    cells :: Seq Cell,
    -- | Whether the rest of the row is erased after them.
    erase :: Bool
  }
  deriving stock (Eq, Show)

-- | What draws the new window over the one drawn before, row by row, top to
-- bottom. A row the old window did not have, or every row if the two differ
-- in width or width mode, is drawn whole, as 'Tendril.Term.Output.paint'
-- draws one; a row it had changes from the first cell that differs to the
-- last, in pieces where more than a few cells between them are unchanged.
-- Rows the old window had below the new one's are not changes: erasing
-- them is the caller's.
--
-- >>> let g t = grid Clusters (offset 12) [row t] Nothing
-- >>> let brief c = (c.row, fromOffset c.col, rowText c.cells, c.erase)
-- >>> map brief (changes (Just (g "abcdefghij")) (g "abXdefghiY"))
-- [(0,2,"X",False),(0,9,"Y",False)]
-- >>> map brief (changes (Just (g "abcdefghij")) (g "abXdeY"))
-- [(0,2,"XdeY",True)]
-- >>> map brief (changes Nothing (g "ab"))
-- [(0,0,"ab",True)]
changes :: Maybe Grid -> Grid -> [Change]
changes old new = concat (zipWith rowChanges [0 ..] (toList new.rows))
  where
    olds = case old of
      Just o | o.width == new.width, o.mode == new.mode -> o.rows
      _ -> Seq.empty
    width = fromOffset new.width
    rowChanges r cs =
      let trailing = fromIntegral (trailingBlanks cs)
       in map (toChange r cs trailing) $ case Seq.lookup (fromIntegral r) olds of
            Just before
              | before == cs -> []
              | otherwise -> map (withTail cs) (spans (Seq.zipWith (/=) before cs))
            Nothing -> [(0, width - 1)]
    -- A span that ends on a glyph the host draws into the next cell too
    -- takes that cell, and that cell may be such a glyph in turn
    -- (regression 52): a wide glyph, whose tail is equal whenever its style
    -- is (regression 50), and a narrow cluster that is wide until a VS15
    -- makes it narrow, which the host blanks the next cell after in the
    -- glyph's style and link as it reads the cluster (regression 51).
    withTail cs (s, e) = case Seq.lookup (fromIntegral e) cs of
      Just c | reachesNext c.glyph, e + 1 < width -> withTail cs (s, e + 1)
      _ -> (s, e)
    reachesNext = \case
      Wide _ -> True
      Narrow t -> peakWidth t >= offset 2
      _ -> False
    -- The cells from @s@ to @e@, cut where the row's trailing plain blanks
    -- start, which are erased instead when the span reaches them. The erase
    -- starts where they start, even before @s@: an earlier frame may have
    -- written spaces there, and the host's reflow counts a written space
    -- (D43). So what the host holds of a row is the row without its trailing
    -- blanks, as 'Tendril.Term.Output.resized' takes it.
    toChange r cs trailing (s, e) =
      let blanks = width - trailing
          erase = e >= blanks
          start = if erase then min s blanks else s
          end = if erase then blanks else e + 1
       in Change
            { row = r,
              col = offset start,
              cells = Seq.take (fromIntegral (end - start)) (Seq.drop (fromIntegral start) cs),
              erase
            }

-- | The spans of a row's differing cells, first and last column, joined
-- across a gap of at most 'gap' unchanged cells.
spans :: Seq Bool -> [(Word, Word)]
spans = Seq.foldrWithIndex (\i d acc -> if d then merge (fromIntegral i) acc else acc) []
  where
    merge i = \case
      (s, e) : rest | s - i - 1 <= gap -> (i, e) : rest
      rest -> (i, i) : rest

-- | The unchanged cells a span runs across rather than splitting: moving the
-- host's cursor over them costs about as much as drawing them.
gap :: Word
gap = 4
