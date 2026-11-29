-- | The VT tendril sends the host (DESIGN.md §5.6): a "Tendril.Render.Grid"
-- drawn as cells, their styles as SGR and their links as OSC 8.
--
-- A 'Region' is what tendril has drawn of the live region and where it left
-- the host's cursor; 'frame' draws a grid's window over it, sending only
-- what changed ("Tendril.Render.Diff"), in synchronized output (2026) when
-- the host has it. 'paint' draws a grid whole, as a frame from nothing does.
module Tendril.Term.Output
  ( -- * Frames
    Region,
    region,
    Sync (..),
    frame,

    -- * Painting whole
    paint,
    sgr,
  )
where

import Data.ByteString.Builder (Builder)
import Data.ByteString.Builder qualified as B
import Data.Sequence qualified as Seq
import Data.Text.Encoding qualified as TE
import GHC.Records (HasField (..))
import Tendril.Render.Diff (Change (..), changes, scroll)
import Tendril.Render.Grid (Cell (..), Glyph (..), Grid, GridPos (..), glyphText, window)
import Tendril.Render.Style (Color (..), Style (..), Underline (..), linkUri, plain)
import Tendril.Text.Units (fromOffset)

-- $setup
-- >>> import Data.ByteString.Builder (toLazyByteString)
-- >>> import Tendril.Render.Style (Style (..), plain, Color (..))

-- | What tendril has drawn of the live region, and where the host's cursor
-- is. Read it as @r.shown@, the window last drawn, and @r.top@, its first
-- row in its grid. Rows and columns are counted from the region's first row
-- and column.
data Region = Region
  { -- The window drawn, if any has been.
    shown_ :: Maybe Grid,
    -- Its first row in its grid.
    top_ :: Word,
    -- The rows from the region's first that are known to be on the host's
    -- screen: every row the cursor has reached. At least one.
    reached :: Word,
    -- The cursor's row.
    atRow :: Word,
    -- Its column, unless a wrap is pending at the last.
    atCol :: Maybe Word,
    -- Whether it is shown, if known.
    visible :: Maybe Bool
  }

-- | The window last drawn, or 'Nothing' before the first frame.
instance HasField "shown" Region (Maybe Grid) where
  getField = (.shown_)

-- | The first row of the window last drawn, in its grid.
instance HasField "top" Region Word where
  getField = (.top_)

-- | Nothing drawn yet: the host's cursor is at the first column of the row
-- the live region starts on, and every row below it is blank.
region :: Region
region = Region {shown_ = Nothing, top_ = 0, reached = 1, atRow = 0, atCol = Just 0, visible = Nothing}

-- | Whether a frame is sent in synchronized output (mode 2026), which the
-- host shows only once it is complete. Without it the host's cursor is
-- hidden while a frame draws, so it is never seen jumping.
data Sync = Synchronized | Unsynchronized
  deriving stock (Eq, Show)

-- | The grid drawn over the region, on a screen this many rows high: the
-- window of it that holds its cursor ("Tendril.Render.Diff.scroll", from
-- the region's last window), with only the cells that differ from the
-- window drawn before ("Tendril.Render.Diff.changes"), the rows that window
-- had below the new one's erased, and the cursor moved to the grid's and
-- shown, or hidden. Nothing is sent when nothing changed. The first frame
-- first resets the host's style and link, as 'paint' does; every frame
-- leaves them reset.
--
-- The grid is laid out at the host's width. After a resize the host may
-- have moved the region's rows, which only the driver can know: a grid of
-- another width or width mode is drawn whole, from where the region's rows
-- were.
frame :: Sync -> Word -> Grid -> Region -> (ByteString, Region)
frame sync height g r = (toStrict (B.toLazyByteString bytes), r')
  where
    top = scroll height (maybe 0 (const r.top_) r.shown_) g
    w = window top (max 1 height) g
    cs = changes r.shown_ w
    newRows = fromIntegral (length w.rows)
    oldRows = maybe 0 (fromIntegral . length . (.rows)) r.shown_
    (drawn, at) = draw (fromOffset w.width) cs r
    (erased, at') = if oldRows > newRows then first (<> "\ESC[J") (moveTo newRows 0 at) else (mempty, at)
    (placed, at'') = case w.cursor of
      Just p -> moveTo p.row (fromOffset p.col) at'
      Nothing -> (mempty, at')
    want = isJust w.cursor
    draws = not (null cs) || oldRows > newRows
    hide = sync == Unsynchronized && draws && r.visible /= Just False
    shows
      | want = if hide || r.visible /= Just True then "\ESC[?25h" else mempty
      | otherwise = if not hide && r.visible /= Just False then "\ESC[?25l" else mempty
    reset = if isNothing r.shown_ then "\ESC[0m" <> osc8 Nothing else mempty
    content = reset <> (if hide then "\ESC[?25l" else mempty) <> drawn <> erased <> placed <> shows
    unchanged = isJust r.shown_ && not draws && r.visible == Just want && (at''.atRow, at''.atCol) == (r.atRow, r.atCol)
    bytes
      | unchanged = mempty
      | sync == Synchronized = "\ESC[?2026h" <> content <> "\ESC[?2026l"
      | otherwise = content
    r' = at'' {shown_ = Just w, top_ = top, visible = Just want}

-- | The changes drawn in order, each from the plain style to the plain
-- style, the cursor moved to each.
draw :: Word -> [Change] -> Region -> (Builder, Region)
draw width cs r0 = foldl' step (mempty, r0) cs
  where
    step (out, a) c =
      let (move, a') = moveTo c.row (fromOffset c.col) a
          end = fromOffset c.col + fromIntegral (Seq.length c.cells)
       in ( out <> move <> drawCells c.cells <> (if c.erase then "\ESC[K" else mempty),
            a' {atCol = if end >= width && not c.erase then Nothing else Just end}
          )

-- | Move the host's cursor to a row and column of the region. Down to a row
-- not yet reached is by newlines, which scroll the host if the region has
-- reached its last row; any other move is by @CUU@, @CUD@, @CUF@, @CUB@ or
-- a carriage return.
moveTo :: Word -> Word -> Region -> (Builder, Region)
moveTo row col a =
  let below = min row (a.reached - 1)
      -- A newline or two to the first column is shorter than CUD and a
      -- carriage return, and scrolls nothing within the rows reached.
      newlines = row > below || (col == 0 && row > a.atRow && row - a.atRow <= 2)
      rows
        | row < a.atRow = csiN (a.atRow - row) 'A'
        | newlines && col == 0 && row - a.atRow <= 2 = mconcat (replicate (fromIntegral (row - a.atRow)) "\r\n")
        | otherwise = csiN (below - a.atRow) 'B' <> mconcat (replicate (fromIntegral (row - below)) "\r\n")
      fromCol = if newlines then Just 0 else a.atCol
      cols = case fromCol of
        Just c
          | c == col -> mempty
          | col == 0 -> "\r"
          | c < col -> csiN (col - c) 'C'
          | otherwise -> csiN (c - col) 'D'
        Nothing -> "\r" <> csiN col 'C'
   in (rows <> cols, a {reached = max a.reached (row + 1), atRow = row, atCol = Just col})

-- | The grid drawn whole, from the host's cursor, which is at the first
-- column of the row the live region starts on. Each row is drawn below the
-- one before, scrolling the host if the region reaches its last row; a row's
-- trailing cells that are blank and plain are erased, not written. Then the
-- cursor is moved to the grid's cursor and shown, or hidden if the grid has
-- none. The host's style and link are reset first and left reset.
--
-- The grid must have no more rows than the host has from the region's first
-- row down: a row scrolled off the top is out of reach of the cursor, and
-- left in the host's scrollback. 'frame' draws a window of the grid as high
-- as the screen.
paint :: Grid -> ByteString
paint g = toStrict . B.toLazyByteString $ "\ESC[0m" <> osc8 Nothing <> rows <> place
  where
    rs = toList g.rows
    width = fromOffset g.width
    rows = mconcat (intersperse "\r\n" (map (drawRow width) rs))
    lastRow = fromIntegral (max 1 (length rs)) - 1 :: Word
    place = case g.cursor of
      Nothing -> "\ESC[?25l"
      Just p ->
        csiN (lastRow - p.row) 'A'
          <> "\r"
          <> csiN (fromOffset p.col) 'C'
          <> "\ESC[?25h"

-- | One row, starting and ending in the plain style.
drawRow :: Word -> Seq Cell -> Builder
drawRow width cs = drawCells kept <> erase
  where
    trailing = Seq.length (Seq.takeWhileR (== Cell Blank plain) cs)
    kept = Seq.take (Seq.length cs - trailing) cs
    -- Erasing from the last column would erase that column: a row drawn to
    -- its end needs none.
    erase = if trailing > 0 && fromIntegral (length kept) < width then "\ESC[K" else mempty

-- | Cells drawn from the plain style, and the style left plain.
drawCells :: Seq Cell -> Builder
drawCells cs = drawn <> transition final plain
  where
    styles = map (.style) (toList cs)
    drawn = mconcat (zipWith (\from c -> transition from c.style <> drawGlyph c.glyph) (plain : styles) (toList cs))
    final = fromMaybe plain (viaNonEmpty last styles)

-- | What changes the host's style from one to the other: SGR when the
-- attributes or colours differ, OSC 8 when the link does. A grid's link is
-- never empty.
transition :: Style -> Style -> Builder
transition from to
  | from == to = mempty
  | otherwise = attrs <> links
  where
    attrs = if from {link = Nothing} == to {link = Nothing} then mempty else sgr to
    links = if from.link == to.link then mempty else osc8 to.link

-- | The SGR that sets a style's attributes and colours from any state: a
-- reset, then what the style has. Its link is OSC 8's, not SGR's.
--
-- >>> toLazyByteString (sgr plain {bold = True, foreground = Palette 1, background = Rgb 1 2 3})
-- "\ESC[0;1;38;5;1;48;2;1;2;3m"
sgr :: Style -> Builder
sgr s = "\ESC[" <> mconcat (intersperse ";" ("0" : params)) <> "m"
  where
    params =
      [p | (True, p) <- [(s.bold, "1"), (s.faint, "2"), (s.italic, "3")]]
        <> underline s.underline
        <> [p | (True, p) <- [(s.blink, "5"), (s.inverse, "7"), (s.invisible, "8"), (s.strikethrough, "9"), (s.overline, "53")]]
        <> color "38" s.foreground
        <> color "48" s.background
        <> color "58" s.underlineColor
    underline = \case
      NoUnderline -> []
      Single -> ["4"]
      Double -> ["4:2"]
      Curly -> ["4:3"]
      Dotted -> ["4:4"]
      Dashed -> ["4:5"]
    color role = \case
      Default -> []
      Palette n -> [role <> ";5;" <> B.word8Dec n]
      Rgb r g b -> [role <> ";2;" <> B.word8Dec r <> ";" <> B.word8Dec g <> ";" <> B.word8Dec b]

-- | Start a link, or end one. Its URI is sent as 'linkUri' has it, with
-- everything but bytes 32 to 126 percent-encoded, so no control character
-- ends the sequence early.
osc8 :: Maybe Text -> Builder
osc8 uri = "\ESC]8;;" <> foldMap (B.byteString . TE.encodeUtf8 . linkUri) uri <> "\ESC\\"

-- | A glyph's text.
drawGlyph :: Glyph -> Builder
drawGlyph = B.byteString . TE.encodeUtf8 . glyphText

-- | @CSI n x@, or nothing when @n@ is 0.
csiN :: Word -> Char -> Builder
csiN n x
  | n == 0 = mempty
  | otherwise = "\ESC[" <> B.wordDec n <> B.char7 x
