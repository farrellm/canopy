{-# LANGUAGE StrictData #-}

-- | Carrying out the core's commands (DESIGN.md §1.4, §6.1 C4), through the
-- effects, against the child's terminal emulator. What a command finds out
-- comes back as events, which the loop steps before the next it reads.
--
-- The child's terminal is region-tagged, so it lives here and never in the
-- model (D25). Like the loop, this asks for neither @IOE@ nor @Concurrent@.
module Canopy.App.Interpret
  ( -- * The child's screen
    ChildScreen,
    withChildScreen,
    childFrame,

    -- * Commands
    command,
    releaseLine,
    gridSize,
  )
where

import Canopy.App.Command (Command (..))
import Canopy.App.Event (Event (..), Place (..))
import Canopy.App.Host (Host, Timer (..), alarm, commit, commitOutput)
import Canopy.App.View (ChildFrame (..), Showing (Hidden, ToLast), noChildFrame)
import Canopy.Child (Child)
import Canopy.Child qualified as Child
import Canopy.Session.Block (Piece (..))
import Canopy.Session.Frame (Erased (..), Slice (..))
import Canopy.Session.Line (Unended, addPiece, endLine, noLine)
import Data.ByteString qualified as BS
import Data.IntMap.Strict qualified as IntMap
import Data.List (dropWhileEnd)
import Data.Ord (clamp)
import Data.Text qualified as T
import Data.Vector (Vector)
import Data.Vector qualified as V
import Effectful (Eff, (:>))
import Effectful.State.Static.Local (State, evalState, get, gets, put)
import Ghostty.Effectful (Ghostty)
import Ghostty.Effectful.Cell (Cell (..))
import Ghostty.Effectful.Color (Palette)
import Ghostty.Effectful.Encode (Bracketing (..), encodePaste)
import Ghostty.Effectful.Event (TerminalEvent (..))
import Ghostty.Effectful.Format (Format (..), FormatOptions (..), Range (..), RowEnd (..), formatOptions, formatRange, rowEnd, rowWraps)
import Ghostty.Effectful.Mode (ModeKey (..))
import Ghostty.Effectful.Point (Coord (..), KnownCoord, Point (..))
import Ghostty.Effectful.Render (FrameData (..), RenderState, cells, dirtyRows, getF, rowY, withFrame, withRenderState)
import Ghostty.Effectful.Style (defaultStyle)
import Ghostty.Effectful.Terminal (GridSize (..), Screen (..), Terminal, TerminalData (..), TerminalOption (..), TrackedRef, extent, feed, fromExtent, getT, moveRef, noCellPixels, refPoint, setT, track)
import Ghostty.Effectful.Terminal qualified as Terminal
import System.Posix.Types (ProcessGroupID)
import Tendril.Editor (Answer (..))
import Tendril.Effect (Completer, History, completions, recall, remember, suggestion)
import Tendril.Term.Input (Size (..))

-- | What is kept of the child's terminal beside it.
data ChildScreen s = ChildScreen
  { -- | the commit watermark (§7.3, D23): the one tracked reference into the
    -- terminal, where the output not yet captured starts
    watermark :: Maybe (TrackedRef s),
    -- | how it came to be where it is
    placed :: Placed,
    -- | while the child holds synchronized output, the rows that were to be
    -- drawn when the hold began, which its render state still shows: none
    -- once the watermark has moved to a mark, where they are printed or are
    -- no output, or if it began on the alternate screen
    held :: Maybe (Maybe Shown),
    -- | the start of a line that has scrolled away in part, which the host is
    -- not given until the line ends or nothing will continue it (D53)
    unended :: Unended,
    -- | the active area's rows as last copied. A frame copies only the rows
    -- that changed (§12.2)
    copied :: IntMap (Vector Cell),
    -- | whether the child's line editor takes a bracketed paste, as last told
    pastes :: Bool,
    -- | the process group that had the child's terminal at the last prompt an
    -- input was sent at, if it is known
    promptGroup :: Maybe ProcessGroupID,
    -- | the palette the terminal started with
    basePalette :: Palette
  }

-- | How the watermark was last placed.
data Placed
  = -- | at a mark, or at a block's end
    AtMark
  | -- | at the active area's first row, once the rows from it had scrolled
    -- away and been captured
    Scrolling
  | -- | where the program started again after erasing the screen
    Erasing Erased
  deriving stock (Eq)

-- | The rows of the active area to draw: the watermark's row and column, and
-- the cursor's.
data Shown = Shown
  { from :: (Int, Int),
    cursor :: (Int, Int),
    -- | the program has erased them since, so that what scrolls away is not
    -- among them: they are held rows
    replaced :: Bool
  }

-- | Run with the child's terminal ready to be drawn and captured from, the
-- watermark at its start.
--
-- Its scrollback holds more rows than one slice of output scrolls
-- ('Canopy.Session.Frame.sliceLimit'), so none is pruned before it is
-- captured ('holdRows').
withChildScreen :: (Ghostty :> es) => Terminal s -> (forall r. RenderState r -> Eff (State (ChildScreen s) : es) a) -> Eff es a
withChildScreen t act = do
  getT t Cols >>= holdRows t
  ref <- track t (Point @'Active 0 0)
  base <- getT t ColorPalette
  withRenderState t $ \rs ->
    evalState ChildScreen {watermark = ref, placed = AtMark, held = Nothing, unended = noLine, copied = mempty, pastes = False, promptGroup = Nothing, basePalette = base} (act rs)

-- | Have the terminal's scrollback hold at least 20,000 rows of this many
-- columns: a row takes 8 bytes a cell, and a little more. The limit is in bytes
-- because the library then uses the pages it prunes again, where with one in
-- lines it maps fresh ones, a sixth of the time of a flood (§12.3).
holdRows :: (Ghostty :> es) => Terminal s -> Word16 -> Eff es ()
holdRows t cols = setT t SetScrollbackMaxBytes (Just (20_000 * (10 * fromIntegral cols + 64)))

-- | Carry out one command, on the child's terminal emulator, returning the
-- events it found out, in order.
command ::
  (State (ChildScreen s) :> es, Host :> es, Child :> es, Ghostty :> es, History :> es, Completer :> es) =>
  Terminal s ->
  Command ->
  Eff es [Event]
command t = \case
  SpawnChild l sz -> one . Spawned <$> Child.spawn l sz
  SendChild c bs -> [] <$ Child.send c bs
  SendUnechoed c bs -> [] <$ Child.sendUnechoed c bs
  PasteToChild c txt -> do
    bs <- encodePaste Bracketed (encodeUtf8 txt)
    [] <$ Child.send c (bs <> "\r")
  SubmitToChild c txt -> [] <$ Child.submit c (encodeUtf8 txt)
  EndSubmissions c -> [] <$ Child.endSubmissions c
  InterruptChild c -> [] <$ Child.interrupt c
  ResizeChild c sz -> do
    Child.resize c sz
    case gridSize sz of
      Nothing -> pure []
      Just g -> holdRows t (fromExtent g.cols) >> Terminal.resize t g noCellPixels >>= fed c
  FeedTerminal c s -> do
    tevs <- feed t s.bytes
    traverse_ (startAgain t) s.erased
    fed c tevs
  ReadEcho c -> one . EchoRead c <$> whenPrimary t Nothing (Just . fromMaybe Piece {vt = "", wraps = False, continues = True} <$> captureRest t ToCursor)
  MoveWatermark -> [] <$ whenPrimary t () (moveWatermark t)
  MoveWatermarkToRow -> [] <$ whenPrimary t () (cursorAt t >>= \p -> putWatermark t AtMark (Point 0 p.row))
  CaptureOutput b -> one . Captured b <$> commitRest t ToCursorOrLast (const True)
  CommitLoose -> [] <$ commitRest t ToCursor (not . blank)
  CommitAbovePrompt -> whenPrimary t [] $ do
    captureRest t ToRowAbove >>= traverse_ (commitPiece t) . mfilter (not . blank)
    command t MoveWatermarkToRow
  CommitBelowPrompt -> do
    below <- whenPrimary t False (belowWatermark t)
    if below then command t CommitLoose else command t MoveWatermark
  CommitOutput p -> [] <$ commitPiece t p
  CommitDocs ds -> [] <$ unless (null ds) (releaseLine t >> commit ds)
  -- As long as Ghostty lets a program hold its screen.
  LimitHold n -> [] <$ alarm HoldTimer 1_000_000 (HoldExpired n)
  WatchQuiet n -> [] <$ alarm QuietTimer quietAfter (Quiet n)
  LimitSetup c us -> [] <$ alarm SetupTimer us (SetupOverdue c)
  LookAt c -> do
    -- The group after the settings: were it read first, a program that took
    -- the terminal between the two would pass for the line editor.
    set <- Child.settings c
    now <- Child.foreground c
    atPrompt <- gets (.promptGroup)
    x <- getT t CursorX
    pure [Looked c set (x > 0) (fromMaybe False ((/=) <$> atPrompt <*> now))]
  NotePrompt c -> do
    g <- Child.foreground c
    [] <$ update (\s -> s {promptGroup = g})
  EndHold -> [] <$ (setT t (SetMode ModeSynchronizedOutput) False >> holding t False)
  Remember e -> [] <$ remember e
  AskHistory q -> one . EditorAnswer . Recalled q <$> recall q
  -- The completer answers on the loop's thread until a slow one needs a
  -- thread of its own (M5.8).
  AskCompletions rev b at -> one . EditorAnswer . Completed rev <$> completions rev b at
  AskHint rev b -> one . EditorAnswer . Hinted rev <$> suggestion rev b
  where
    -- Only a mark asks where the cursor is, and most output has none. That is
    -- against where the watermark was before what scrolled is captured.
    fed c tevs = do
      p <- if any isMark tevs then place t else pure Unplaced
      gone <- captureScrolled t
      traverse_ (holding t) (viaNonEmpty last [begun | RenderHold begun <- tevs])
      now <- getT t (Mode ModeBracketedPaste)
      before <- gets (.pastes)
      when (now /= before) (update (\s -> s {pastes = now}))
      pure (map (Scrolled c) gone <> [PasteMode c now | now /= before] <> [Fed c p tevs])
    isMark = \case
      SemanticPrompt _ -> True
      _ -> False
    blank p = BS.all (`BS.elem` " \r\n") p.vt

-- | How long a child writes nothing before it has gone quiet, in microseconds
-- (§6.4): more than a shell takes between the marks of one prompt, and less
-- than a person takes to answer a question.
quietAfter :: Int
quietAfter = 100_000

-- | The emulator's grid for a host of this size, if it has one: a size the
-- terminal does not say is 0, which a grid cannot be.
gridSize :: Size -> Maybe GridSize
gridSize sz = GridSize <$> dim sz.columns <*> dim sz.rows
  where
    dim = extent . fromIntegral . clamp (0, 0xFFFF)

-- * The watermark

-- | Put the watermark at the child's cursor. It is for the primary screen,
-- which the caller has checked is active: a full-screen program's marks frame
-- nothing.
moveWatermark :: (State (ChildScreen s) :> es, Host :> es, Ghostty :> es) => Terminal s -> Eff es ()
moveWatermark t = cursorAt t >>= putWatermark t AtMark

-- | Put the watermark at a cell of the active area. Rows that are held are
-- still to be drawn if the program only erased them (regression 146). Unless
-- it follows what scrolls away, nothing will continue a line whose start is
-- held back.
putWatermark :: (State (ChildScreen s) :> es, Host :> es, Ghostty :> es) => Terminal s -> Placed -> Point 'Active -> Eff es ()
putWatermark t how p = do
  mark <- gets (.watermark)
  ref <- case mark of
    Just ref -> Just ref <$ moveRef ref p
    Nothing -> track t p
  let still r = case how of
        Erasing _ -> Just r {replaced = True}
        AtMark -> Nothing
        Scrolling -> Just r
  update (\s -> s {watermark = ref, placed = how, held = (>>= still) <$> s.held})
  unless (how == Scrolling) (releaseLine t)

-- | The program has erased the screen, or what is below its cursor. If that
-- has the watermark in it, it starts again from there, and so does the output
-- to capture. If it has not, only output still to be captured is gone. At the
-- active area's start, where output that scrolled away left the watermark, it
-- starts again too, and no longer goes on the line that did (regression 149),
-- which is printed as it is.
startAgain :: (State (ChildScreen s) :> es, Host :> es, Ghostty :> es) => Terminal s -> Erased -> Eff es ()
startAgain t how = whenPrimary t () $ do
  p <- cursorAt t
  mark <- watermarkAt @'Active
  was <- gets (.placed)
  case how of
    Screenful -> again Screenful (Point 0 0)
    BelowCursor
      | p == Point 0 0 -> when (mark /= Just p || was == Scrolling) (again Screenful p)
      | Just w <- mark, (p.row, p.col) < (w.row, w.col) -> again BelowCursor p
      | otherwise -> pass
  where
    again e = putWatermark t (Erasing e)

-- | Where the child's cursor is, against the watermark. A slice of output
-- ends at a mark, so after one this is where the mark is.
--
-- A program that erased the screen may have started again above the row of the
-- input, so its rows do not say that a prompt is an old one (regression 143).
-- But a shell erases its prompt to draw it again, and then the prompt's start
-- is where it erased from.
place :: (State (ChildScreen s) :> es, Ghostty :> es) => Terminal s -> Eff es Place
place t = whenPrimary t Unplaced $ do
  mark <- watermarkAt @'Active
  p <- cursorAt t
  how <- gets (.placed)
  pure $ case (how, mark) of
    (Erasing BelowCursor, Just w) | p == w -> NotBelow
    (Erasing _, _) -> Unplaced
    -- What it was placed at has scrolled away.
    (Scrolling, _) -> Below
    -- And here just now: it is above the cursor, which never leaves the
    -- active area.
    (AtMark, Nothing) -> Below
    (AtMark, Just w) -> if p.row <= w.row then NotBelow else Below

-- | Where the watermark's cell is, if it still has one there.
watermarkAt :: forall c s es. (State (ChildScreen s) :> es, Ghostty :> es, KnownCoord c) => Eff es (Maybe (Point c))
watermarkAt = get @(ChildScreen s) >>= maybe (pure Nothing) (refPoint @c) . (.watermark)

-- | Whether the child's cursor is on a lower row than the watermark, which it is
-- if that has scrolled away.
belowWatermark :: (State (ChildScreen s) :> es, Ghostty :> es) => Terminal s -> Eff es Bool
belowWatermark t = do
  mark <- watermarkAt @'Active
  p <- cursorAt t
  how <- gets (.placed)
  pure (how == Scrolling || maybe True ((< p.row) . (.row)) mark)

-- | Where the child's cursor is.
cursorAt :: (Ghostty :> es) => Terminal s -> Eff es (Point 'Active)
cursorAt t = Point <$> getT t CursorX <*> (fromIntegral <$> getT t CursorY)

-- | Change what is kept, now: a change left for later would keep the state
-- before it, and that one the state before, with the rows they had copied.
update :: (State (ChildScreen s) :> es) => (ChildScreen s -> ChildScreen s) -> Eff es ()
update f = get >>= \s -> put $! f s

-- * Capturing

-- | The rows from the watermark on that have scrolled out of the active area,
-- if any, which nothing can change now. The watermark goes to the active
-- area's first row.
--
-- If the watermark's cell is gone, more scrolled away in one slice than the
-- scrollback holds, which few bytes can do only by sequences that scroll or
-- repeat. What is left of it is captured.
--
-- If the last of them is a line's that goes on in the active area, that line's
-- rows are a piece of their own, so that only they are held back from the host
-- until the line ends (D53).
captureScrolled :: (State (ChildScreen s) :> es, Host :> es, Ghostty :> es) => Terminal s -> Eff es [Piece]
captureScrolled t = whenPrimary t [] $ do
  top <- fromIntegral <$> getT t ScrollbackRows
  start <- fromMaybe (Point 0 0) <$> watermarkAt @'Grid
  if start.row >= top
    then pure []
    else do
      cols <- getT t Cols
      let lastRow = top - 1
      end <- rowEnd t (Point @'Grid 0 lastRow)
      let wraps = maybe False (.softWrapped) end
      -- The last row that ends a line, if one before the last does.
      whole <- if wraps then lineEnd start.row lastRow else pure Nothing
      above <- traverse (captureSpan t start . Point (cols - 1)) whole
      let from = maybe start (Point 0 . (+ 1)) whole
      vt <-
        if maybe False (.wideNext) end
          then captureShort t from (Point (cols - 1) lastRow)
          else captureSpan t from (Point (cols - 1) lastRow)
      !continues <- gets ((== Scrolling) . (.placed))
      putWatermark t Scrolling (Point 0 0)
      -- A held frame still shows these rows, which are now above it.
      let below r
            | r.replaced = r
            | otherwise = r {from = let (y, _) = r.from in (y + fromIntegral (top - start.row), 0)}
      update (\s -> s {held = fmap below <$> s.held})
      pure $ case above of
        Nothing -> [Piece {vt, wraps, continues}]
        Just ls -> [Piece {vt = ls, wraps = False, continues}, Piece {vt, wraps, continues = True}]
  where
    -- The nearest row above this one, from the first on, that is not
    -- soft-wrapped.
    lineEnd first' row
      | row <= first' = pure Nothing
      | otherwise =
          rowWraps t (Point @'Grid 0 (row - 1)) >>= \case
            Just True -> lineEnd first' (row - 1)
            _ -> pure (Just (row - 1))

-- | Capture the rest of the output, print it if it is to be, and put the
-- watermark at the cursor; what was captured. In that order, since the rest
-- may continue the line that is held back, which moving the watermark
-- releases. So does this on the alternate screen, where it does not move.
commitRest :: (State (ChildScreen s) :> es, Host :> es, Ghostty :> es) => Terminal s -> Extent -> (Piece -> Bool) -> Eff es (Maybe Piece)
commitRest t to printed = do
  found <- whenPrimary t Nothing (captureRest t to)
  traverse_ (commitPiece t) (mfilter printed found)
  whenPrimary t () (moveWatermark t)
  found <$ releaseLine t

-- | How far what is captured from the watermark on goes.
data Extent
  = -- | to the cursor
    ToCursor
  | -- | to the cursor, or if that is above the watermark, to the last row that
    -- holds anything. A program may end so, having erased nothing: what it wrote
    -- above the watermark is over the output of earlier blocks, which is printed
    -- and cannot be changed
    ToCursorOrLast
  | -- | to the end of the row above the cursor's
    ToRowAbove
  deriving stock (Eq)

-- | What the primary screen holds from the watermark on, if anything.
captureRest :: (State (ChildScreen s) :> es, Ghostty :> es) => Terminal s -> Extent -> Eff es (Maybe Piece)
captureRest t to = do
  top <- fromIntegral <$> getT t ScrollbackRows
  -- To the end of the row above is to the start of the cursor's.
  (x, pending) <- if to == ToRowAbove then pure (0, False) else (,) <$> getT t CursorX <*> getT t CursorPendingWrap
  y <- (top +) . fromIntegral <$> getT t CursorY
  cols <- getT t Cols
  rows <- getT t Rows
  start <- fromMaybe (Point 0 0) <$> watermarkAt @'Grid
  !continues <- gets ((== Scrolling) . (.placed))
  let -- The last cell before the cursor, which waits on the last cell it
      -- wrote when the next character is to wrap.
      end
        | pending = Just (Point x y)
        | x > 0 = Just (Point (x - 1) y)
        | y > 0 = Just (Point (cols - 1) (y - 1))
        | otherwise = Nothing
      piece vt = Piece {vt, wraps = False, continues}
  case end of
    Just e | (start.row, start.col) <= (e.row, e.col) -> do
      vt <- captureSpan t start e
      -- The terminal starts a prompt on a row of its own, so what is left of
      -- the row before it, if nothing was written there, is no line of output
      -- (regression 178).
      pure (piece vt <$ guard (not (BS.null vt && start.col > 0 && start.row == e.row)))
    _
      | to == ToCursorOrLast && (y, x) < (start.row, start.col) -> do
          vt <- fromMaybe "" <$> formatRange t (vtOptions {trim = True}) (Span start (Point (cols - 1) (top + fromIntegral rows - 1)))
          let kept = BS.dropWhileEnd (`BS.elem` "\r\n") vt
          pure (if BS.null kept then Nothing else Just (piece kept))
      | otherwise -> pure Nothing

-- | A span of the terminal as VT, its soft wraps removed.
captureSpan :: (Ghostty :> es) => Terminal s -> Point 'Grid -> Point 'Grid -> Eff es ByteString
captureSpan t a b = fromMaybe "" <$> formatRange t vtOptions (Span a b)

-- | A span that ends at a column left empty for a wide character, without that
-- column: it is captured as the character, which the next piece starts with
-- (regression 145). Cells just before it that nothing was written to are not
-- captured at the end of a span, and are spaces here, as they are where the
-- formatter joins the two rows itself.
captureShort :: (Ghostty :> es) => Terminal s -> Point 'Grid -> Point 'Grid -> Eff es ByteString
captureShort t a b = go 0 (b.col - min 1 b.col)
  where
    first' = if a.row == b.row then a.col else 0
    go gap col
      | b.col == 0 || a.row == b.row && a.col > col = pure (spaces gap)
      | otherwise = do
          cell <- captureSpan t (Point col b.row) (Point col b.row)
          if BS.null cell && col > first'
            then go (gap + 1) (col - 1)
            else (<> spaces (if BS.null cell then gap + 1 else gap)) <$> captureSpan t a (Point col b.row)
    spaces n = BS.replicate n 0x20

-- | How output is captured: every cell it wrote, its blank ones too.
vtOptions :: FormatOptions
vtOptions = (formatOptions Vt) {unwrap = True, trim = False}

-- * Printing

-- | Print captured output above the live region, but for the start of a line
-- whose end is still to come, which is held back (§7.3, D53).
commitPiece :: (State (ChildScreen s) :> es, Host :> es) => Terminal s -> Piece -> Eff es ()
commitPiece t p = printing t (addPiece p)

-- | Print the start of a line that is held back, if there is one: nothing
-- will continue it.
releaseLine :: (State (ChildScreen s) :> es, Host :> es) => Terminal s -> Eff es ()
releaseLine t = printing t (\h -> (maybeToList (endLine h), noLine))

-- | Print what this takes from the line that is held back, and keep the rest.
printing :: forall s es. (State (ChildScreen s) :> es, Host :> es) => Terminal s -> (Unended -> ([ByteString], Unended)) -> Eff es ()
printing _ f = do
  (now, rest) <- gets @(ChildScreen s) (f . (.unended))
  update @s (\s -> s {unended = rest})
  traverse_ commitOutput now

-- * Drawing

-- | The child's rows to draw now, copied from its terminal.
childFrame :: (State (ChildScreen s) :> es, Ghostty :> es) => Terminal s -> RenderState r -> Showing -> Eff es ChildFrame
childFrame t rs how = do
  base <- gets (.basePalette)
  if how == Hidden
    then pure (noChildFrame base)
    else whenPrimary t (noChildFrame base) $ do
      region <- gets (.held) >>= maybe (Just <$> liveRows t) pure
      -- Consumed whatever is drawn, so what changed is always copied.
      -- The palette is the frame's too: a held frame keeps the one that its
      -- rows were to be drawn with (regression 156).
      palette <- withFrame rs $ \f -> do
        changed <- dirtyRows f >>= traverse (\r -> (fromIntegral (rowY r),) <$> cells r)
        update (\s -> s {copied = IntMap.union (IntMap.fromList changed) s.copied})
        getF f RenderColorPalette
      copied <- gets (.copied)
      high <- fromIntegral <$> getT t Rows
      let rows = maybe [] (cutRows (how == ToLast) (IntMap.takeWhileAntitone (< high) copied)) region
      pure ChildFrame {rows, palette, basePalette = base}

-- | The rows from the watermark's to the cursor's, and if asked, on to the
-- last that holds anything.
cutRows :: Bool -> IntMap (Vector Cell) -> Shown -> [Vector Cell]
cutRows toLast rows r = map snd written <> (if toLast then dropWhileEnd (V.all untouched) (map snd below) else [])
  where
    (top, left) = r.from
    (y, x) = r.cursor
    -- The first column of a row that is output.
    start n = if n == top then left else 0
    -- What is before the cursor, whose row is output once something is on it.
    (written, below) =
      span
        (\(n, _) -> n < y || n == y && x > start n)
        [(n, V.drop (start n) cs) | (n, cs) <- IntMap.toAscList (IntMap.dropWhileAntitone (< top) rows)]
    untouched c = T.null (T.strip c.text) && isNothing c.background && c.style == defaultStyle

-- | The rows to draw, as the terminal is now.
liveRows :: (State (ChildScreen s) :> es, Ghostty :> es) => Terminal s -> Eff es Shown
liveRows t = do
  mark <- watermarkAt @'Active
  p <- cursorAt t
  pure Shown {from = maybe (0, 0) at mark, cursor = at p, replaced = False}
  where
    at p = (fromIntegral p.row, fromIntegral p.col)

-- | A synchronized-output hold has just begun, at the end of a slice, or
-- ended. The render state keeps the screen as it was, and here is which of its
-- rows were to be drawn: none if it is the alternate screen's, which the
-- program may leave before the hold ends (regression 154).
holding :: (State (ChildScreen s) :> es, Ghostty :> es) => Terminal s -> Bool -> Eff es ()
holding t = \case
  True -> whenPrimary t Nothing (Just <$> liveRows t) >>= \r -> update (\s -> s {held = Just r})
  False -> update (\s -> s {held = Nothing})

-- | Run the action if the terminal's primary screen is active, or return the
-- value.
whenPrimary :: (Ghostty :> es) => Terminal s -> a -> Eff es a -> Eff es a
whenPrimary t a act =
  getT t ActiveScreen >>= \case
    Primary -> act
    Alternate -> pure a
