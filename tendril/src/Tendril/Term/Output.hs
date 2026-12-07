{-# LANGUAGE StrictData #-}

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

    -- * Commits and the region's end
    commit,
    release,

    -- * Resizes
    Reflow (..),
    resized,

    -- * Painting whole
    paint,
    sgr,
  )
where

import Data.ByteString.Builder (Builder)
import Data.ByteString.Builder qualified as B
import Data.ByteString.Lazy qualified as LBS
import Data.Sequence qualified as Seq
import Data.Text.Encoding qualified as TE
import GHC.Records (HasField (..))
import Tendril.Render.Diff (Change (..), changes, scroll)
import Tendril.Render.Grid (Cell (..), Glyph (..), Grid, GridPos (..), glyphText, trailingBlanks, window)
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
-- have moved the region's rows: send 'resized' first, which returns to the
-- region's first row and gives a region with nothing drawn. A grid of
-- another width or width mode is drawn whole, from where the region's rows
-- were.
frame :: Sync -> Word -> Grid -> Region -> (ByteString, Region)
frame sync height g r = (synchronized sync content, r')
  where
    (content, r') = frameBody sync height g r

-- | A frame's bytes, not yet wrapped in synchronized output.
frameBody :: Sync -> Word -> Grid -> Region -> (Builder, Region)
frameBody sync height g r = (content, r')
  where
    top = scroll height r.top_ g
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
    -- Whether the cursor is shown once the frame has hidden it or not.
    during = if hide then Just False else r.visible
    shows
      | during == Just want = mempty
      | want = "\ESC[?25h"
      | otherwise = "\ESC[?25l"
    reset = if isNothing r.shown_ then "\ESC[0m" <> osc8 Nothing else mempty
    content = reset <> (if hide then "\ESC[?25l" else mempty) <> drawn <> erased <> placed <> shows
    r' = at'' {shown_ = Just w, top_ = top, visible = Just want}

-- | Bytes in synchronized output (2026), if the host has it and there are
-- any.
synchronized :: Sync -> Builder -> ByteString
synchronized sync content
  | sync == Synchronized && not (LBS.null sent) = toStrict ("\ESC[?2026h" <> sent <> "\ESC[?2026l")
  | otherwise = toStrict sent
  where
    sent = B.toLazyByteString content

-- | Grids committed above the live region (DESIGN.md §5.6): the region
-- erased, each grid's rows printed whole where it was, each row ended by a
-- line break, so they go into the host's scrollback as output does and are
-- never drawn again; then the live grid, if there is one, drawn whole below
-- them as a 'frame' on a screen this many rows high draws it. This is
-- reedline's external printer: output that arrives while the user types
-- appears above the input, which stays where the user is looking. All of
-- it is one write in synchronized output when the host has it; without it
-- the cursor is hidden while it draws.
--
-- Each committed grid is laid out at the host's width. A commit taller than
-- the screen scrolls its first rows into the host's scrollback, which is
-- where committed rows belong.
--
-- >>> import Tendril.Render.Grid (Cell (..), Glyph (..), GridPos (..), grid)
-- >>> import Tendril.Text.Units (offset)
-- >>> import Tendril.Text.Width (WidthMode (..))
-- >>> let line t = [Cell (Narrow (one c)) plain | c <- toString (t :: Text)]
-- >>> let live = grid Clusters (offset 8) [line "> ab"] (Just (GridPos 0 (offset 4)))
-- >>> let (_, r) = frame Synchronized 10 live region
-- >>> fst (commit Unsynchronized 10 [grid Clusters (offset 8) [line "out"] Nothing] (Just live) r)
-- "\ESC[?25l\r\ESC[J\ESC[0m\ESC]8;;\ESC\\out\ESC[K\r\n\ESC[0m\ESC]8;;\ESC\\> ab\ESC[K\ESC[?25h"
commit :: Sync -> Word -> [Grid] -> Maybe Grid -> Region -> (ByteString, Region)
commit sync height gs live r = (synchronized sync (hide <> erased <> printed <> drawn), r')
  where
    hide = if sync == Unsynchronized && r.visible /= Just False then "\ESC[?25l" else mempty
    -- The region's rows go: from its first row down, or nothing if it has
    -- drawn none. A fresh region's cursor is where the region starts.
    erased
      | isJust r.shown_ = fst (moveTo 0 0 r) <> "\ESC[J"
      | otherwise = mempty
    printed
      | null gs = mempty
      | otherwise = "\ESC[0m" <> osc8 Nothing <> foldMap (\g -> foldMap (\cs -> drawRow (fromOffset g.width) cs <> "\r\n") g.rows) gs
    -- The live region starts again on the row after the commits, with
    -- nothing drawn and the cursor hidden, if it was.
    fresh = region {visible = if isEmpty hide then r.visible else Just False}
    (drawn, r') = case live of
      Just g -> frameBody sync height g fresh
      Nothing
        | isEmpty hide -> (mempty, fresh)
        | otherwise -> ("\ESC[?25h", fresh {visible = Just True})
    isEmpty b = LBS.null (B.toLazyByteString b)

-- | The live region is done, as when an input is submitted: the cursor goes
-- to the first column of the row below the rows last drawn, which scrolls
-- the host if they reach its last row, and is shown. What was drawn stays
-- on the host, and goes into its scrollback as output does; the next
-- region starts on the cursor's row.
--
-- >>> import Tendril.Render.Grid (Cell (..), Glyph (..), GridPos (..), grid)
-- >>> import Tendril.Text.Units (offset)
-- >>> import Tendril.Text.Width (WidthMode (..))
-- >>> let row = [Cell (Narrow "x") plain]
-- >>> let (_, r) = frame Synchronized 10 (grid Clusters (offset 4) [row, row] (Just (GridPos 0 (offset 1)))) region
-- >>> fst (release r)
-- "\r\n\r\n"
-- >>> fst (release region)
-- ""
release :: Region -> (ByteString, Region)
release r = case r.shown_ of
  Nothing -> ("", region)
  Just w ->
    let (move, _) = moveTo (fromIntegral (length w.rows)) 0 r
        shows = if r.visible == Just True then mempty else "\ESC[?25h"
     in (toStrict (B.toLazyByteString (move <> shows)), region)

-- | What the host does to the rows on its screen when it becomes narrower.
data Reflow
  = -- | A row longer than the new width goes on in the rows below it, as
    -- Ghostty, kitty, WezTerm, iTerm2, VTE and Konsole do. A row tendril drew
    -- ended in a line break, not a wrap, so no row joins the one below when
    -- the host widens.
    Rewraps
  | -- | A row is cut at the new width, as xterm does.
    Truncates
  deriving stock (Eq, Show)

-- | After the host's width changed to this: return the cursor to where
-- the region's first row now is, erase from there to the end of the
-- screen, and start again from a region with nothing drawn, so the next
-- 'frame' draws its grid whole at the new width.
--
-- Where the first row now is, is worked out from the window last drawn:
-- under 'Rewraps' each row above the cursor's takes as many rows of the new
-- width as its cells up to its trailing blanks need (the host counts a
-- written space, and a frame erases a row from its trailing blanks, so it
-- holds no written space after them), a wide glyph that would not fit moved
-- to the next; and the cursor's own row as many as come before the cursor.
-- A host that has
-- scrolled the region's first rows into its scrollback to keep the cursor on
-- its screen leaves them there: the cursor stops at the screen's top. A
-- reflow with more rows than the screen holds may instead drop blank rows
-- below the output to keep the cursor on the last row, as libghostty-vt's
-- does, and then the first row is higher than worked out here; only a
-- cursor position report finds it.
--
-- >>> import Tendril.Render.Grid (Cell (..), Glyph (..), GridPos (..), grid)
-- >>> import Tendril.Text.Units (offset)
-- >>> import Tendril.Text.Width (WidthMode (..))
-- >>> let row = replicate 6 (Cell (Narrow "x") plain)
-- >>> let g = grid Clusters (offset 6) [row, row, []] (Just (GridPos 2 (offset 0)))
-- >>> let (_, r) = frame Synchronized 10 g region
-- >>> fst (resized Rewraps 4 r)
-- "\r\ESC[4A\ESC[J"
-- >>> fst (resized Truncates 4 r)
-- "\r\ESC[2A\ESC[J"
-- >>> fst (resized Rewraps 4 region)
-- "\r\ESC[J"
resized :: Reflow -> Word -> Region -> (ByteString, Region)
resized reflow width r = (toStrict (B.toLazyByteString bytes), region)
  where
    bytes = case r.shown_ of
      Nothing -> "\r\ESC[J"
      Just w -> "\r" <> csiN (up w) 'A' <> "\ESC[J"
    up w = case reflow of
      Truncates -> r.atRow
      Rewraps ->
        let above = toList (Seq.take (fromIntegral r.atRow) w.rows)
            at = fromMaybe Seq.empty (Seq.lookup (fromIntegral r.atRow) w.rows)
            col = fromMaybe (fromOffset w.width - 1) r.atCol
            -- A row takes one row, and one more for each wrap of what it holds.
            rowsOf cs = fst (rewrap width (Seq.take (Seq.length cs - trailingBlanks cs) cs)) + 1
         in sum (map rowsOf above)
              + cursorRow width at col

-- | The cells packed into rows of the width: the row the last of them ends
-- on, from 0, and the column after it. A wide glyph that does not fit at the
-- end of a row starts the next.
rewrap :: Word -> Seq Cell -> (Word, Word)
rewrap width = foldl' place (0, 0)
  where
    place (row, col) c = case c.glyph of
      WideTail -> (row, col)
      Wide _ -> fit 2 (row, col)
      _ -> fit 1 (row, col)
    fit n (row, col)
      | col + n > width && col > 0 = (row + 1, n)
      | otherwise = (row, col + n)

-- | The row, from the first of its own, that the cursor is on when its row
-- is packed into rows of the width: the row of the cell it is on (a wide
-- glyph's, if it is on its tail), or past the cells, the row after the last
-- if that is full. A cursor on a wide glyph that moves to the next row
-- stays in the cell the glyph leaves blank at the end of the row before,
-- as libghostty-vt's reflow keeps it.
cursorRow :: Word -> Seq Cell -> Word -> Word
cursorRow width cs col = case Seq.lookup (fromIntegral col) cs of
  Just c
    | Wide _ <- c.glyph,
      (row, at) <- rewrap width (Seq.take (fromIntegral col) cs),
      width > 1 && at + 1 == width ->
        row
  Just _ -> fst (rewrap width (Seq.take (fromIntegral col + 1) cs))
  Nothing -> case rewrap width cs of
    (row, c)
      | c >= width -> row + 1
      | otherwise -> row

-- | The changes drawn in order, each from the plain style to the plain
-- style, the cursor moved to each.
draw :: Word -> [Change] -> Region -> (Builder, Region)
draw width cs r0 = foldl' step (mempty, r0) cs
  where
    step (out, a) c =
      let (move, a') = moveTo c.row (fromOffset c.col) a
          end = fromOffset c.col + fromIntegral (Seq.length c.cells)
          a'' = a' {atCol = if end >= width && not c.erase then Nothing else Just end}
       in a'' `seq` (out <> move <> drawCells c.cells <> (if c.erase then "\ESC[K" else mempty), a'')

-- | Move the host's cursor to a row and column of the region. Down to a row
-- not yet reached is by newlines, which scroll the host if the region has
-- reached its last row; any other move is by @CUU@, @CUD@, @CUF@, @CUB@ or
-- a carriage return.
moveTo :: Word -> Word -> Region -> (Builder, Region)
moveTo row col a =
  let below = min row (a.reached - 1)
      -- A newline or two to the first column is shorter than CUD and a
      -- carriage return, and scrolls nothing within the rows reached.
      -- The row the newlines start from, if any are sent.
      start = if col == 0 && row > a.atRow && row - a.atRow <= 2 then a.atRow else below
      rows
        | row < a.atRow = csiN (a.atRow - row) 'A'
        | otherwise = csiN (start - a.atRow) 'B' <> mconcat (replicate (fromIntegral (row - start)) "\r\n")
      fromCol = if row > start then Just 0 else a.atCol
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
    trailing = trailingBlanks cs
    kept = Seq.take (Seq.length cs - trailing) cs
    -- Erasing from the last column would erase that column: a row drawn to
    -- its end needs none.
    erase = if trailing > 0 && fromIntegral (length kept) < width then "\ESC[K" else mempty

-- | Cells drawn from the plain style, and the style left plain.
drawCells :: Seq Cell -> Builder
drawCells cs = drawn <> transition final plain
  where
    drawn = mconcat (zipWith (\from c -> transition from c.style <> drawGlyph c.glyph) (plain : map (.style) (toList cs)) (toList cs))
    final = maybe plain (.style) (Seq.lookup (Seq.length cs - 1) cs)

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
