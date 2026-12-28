-- | Carrying out the core's commands (DESIGN.md §1.4, §6.1 C4), through the
-- effects, against the child's terminal emulator. What a command finds out
-- comes back as events, which the loop steps before the next it reads.
--
-- The child's terminal is region-tagged, so it lives here and never in the
-- model (D25). Like the loop, this asks for neither @IOE@ nor @Concurrent@.
module Canopy.App.Interpret
  ( command,
    Watermark,
    runWatermark,
    gridSize,
  )
where

import Canopy.App.Command (Command (..))
import Canopy.App.Event (Event (..), Place (..))
import Canopy.App.Host (Host, commit)
import Canopy.Child (Child)
import Canopy.Child qualified as Child
import Data.Ord (clamp)
import Effectful (Eff, (:>))
import Effectful.State.Static.Local (State, evalState, get, put)
import Ghostty.Effectful (Ghostty)
import Ghostty.Effectful.Event (TerminalEvent (..))
import Ghostty.Effectful.Format (Format (..), FormatOptions (..), Range (..), formatOptions, formatRange)
import Ghostty.Effectful.Point (Coord (..), Point (..))
import Ghostty.Effectful.Terminal (GridSize (..), Screen (..), Terminal, TerminalData (..), TrackedRef, extent, feed, getT, moveRef, noCellPixels, refPoint, track)
import Ghostty.Effectful.Terminal qualified as Terminal
import Tendril.Editor (Answer (..))
import Tendril.Effect (Completer, History, completions, recall, remember, suggestion)
import Tendril.Term.Input (Size (..))

-- | The commit watermark (§7.3, D23): the one tracked reference into the
-- child's terminal, where the output not yet captured starts. 'Nothing'
-- until it is first placed.
newtype Watermark s = Watermark (Maybe (TrackedRef s))

-- | Run with no watermark placed yet.
runWatermark :: Eff (State (Watermark s) : es) a -> Eff es a
runWatermark = evalState (Watermark Nothing)

-- | Carry out one command, on the child's terminal emulator, returning the
-- events it found out, in order.
command ::
  (State (Watermark s) :> es, Host :> es, Child :> es, Ghostty :> es, History :> es, Completer :> es) =>
  Terminal s ->
  Command ->
  Eff es [Event]
command t = \case
  SpawnChild l sz -> one . Spawned <$> Child.spawn l sz
  SendChild c bs -> [] <$ Child.send c bs
  InterruptChild c -> [] <$ Child.interrupt c
  ResizeChild c sz -> do
    Child.resize c sz
    case gridSize sz of
      Nothing -> pure []
      Just g -> Terminal.resize t g noCellPixels >>= fed c
  FeedTerminal c bs -> feed t bs >>= fed c
  MoveWatermark -> [] <$ moveWatermark t
  CaptureOutput b plain -> one . uncurry (Captured b) <$> captureOutput t plain
  CommitDocs ds -> [] <$ commit ds
  Remember e -> [] <$ remember e
  AskHistory q -> one . EditorAnswer . Recalled q <$> recall q
  -- The completer answers on the loop's thread until a slow one needs a
  -- thread of its own (M5.8).
  AskCompletions rev b at -> one . EditorAnswer . Completed rev <$> completions rev b at
  AskHint rev b -> one . EditorAnswer . Hinted rev <$> suggestion rev b
  where
    -- Only a mark asks where the cursor is, and most output has none.
    fed c tevs = (\p -> [Fed c p tevs]) <$> (if any isMark tevs then place t else pure Unplaced)
    isMark = \case
      SemanticPrompt _ -> True
      _ -> False

-- | The emulator's grid for a host of this size, if it has one: a size the
-- terminal does not say is 0, which a grid cannot be.
gridSize :: Size -> Maybe GridSize
gridSize sz = GridSize <$> dim sz.columns <*> dim sz.rows
  where
    dim = extent . fromIntegral . clamp (0, 0xFFFF)

-- | Put the watermark at the child's cursor. It is for the primary screen: a
-- full-screen program's marks frame nothing.
moveWatermark :: (State (Watermark s) :> es, Ghostty :> es) => Terminal s -> Eff es ()
moveWatermark t = whenPrimary t () $ do
  p <- Point @'Active <$> getT t CursorX <*> (fromIntegral <$> getT t CursorY)
  get >>= \case
    Watermark (Just ref) -> void (moveRef ref p)
    Watermark Nothing -> track t p >>= put . Watermark

-- | Where the child's cursor is, against the watermark. A slice of output
-- ends at a mark, so after one this is where the mark is. A watermark that has
-- scrolled out of the active area is above the cursor, which never leaves it.
place :: (State (Watermark s) :> es, Ghostty :> es) => Terminal s -> Eff es Place
place t =
  whenPrimary t Unplaced $
    get >>= \case
      Watermark Nothing -> pure Below
      Watermark (Just ref) -> do
        y <- fromIntegral <$> getT t CursorY
        mark <- refPoint @'Active ref
        pure $ case mark of
          Just p | y <= p.row -> NotBelow
          _ -> Below

-- | What the child's terminal holds from the watermark to its cursor, as VT
-- with its soft wraps removed, and as plain text if asked.
--
-- If the watermark's cell is gone (the program reset the terminal, or its row
-- was pruned), all that is left was written after it, so the output is
-- everything. If the cursor is before it, the program has cleared the screen
-- and started again from its top, and so does the output.
captureOutput :: (State (Watermark s) :> es, Ghostty :> es) => Terminal s -> Bool -> Eff es (ByteString, Maybe Text)
captureOutput t plain =
  whenPrimary t nothing $
    get >>= \case
      Watermark Nothing -> pure nothing
      Watermark (Just ref) -> do
        top <- fromIntegral <$> getT t ScrollbackRows
        x <- getT t CursorX
        y <- (top +) . fromIntegral <$> getT t CursorY
        pending <- getT t CursorPendingWrap
        cols <- getT t Cols
        mark <- refPoint @'Grid ref
        let start = case mark of
              Nothing -> Point 0 0
              Just p | (p.row, p.col) > (y, x) -> Point 0 top
              Just p -> p
            -- The last cell before the cursor, which waits on the last cell
            -- it wrote when the next character is to wrap.
            end
              | pending = Just (Point x y)
              | x > 0 = Just (Point (x - 1) y)
              | y > 0 = Just (Point (cols - 1) (y - 1))
              | otherwise = Nothing
            range o e = fromMaybe "" <$> formatRange t o {unwrap = True, trim = False} (Span start e)
        case end of
          Just e | (start.row, start.col) <= (e.row, e.col) -> do
            vt <- range (formatOptions Vt) e
            txt <- if plain then Just . decodeUtf8 <$> range (formatOptions Plain) e else pure Nothing
            pure (vt, txt)
          _ -> pure nothing
  where
    nothing = ("", if plain then Just "" else Nothing)

-- | Run the action if the terminal's primary screen is active, or return the
-- value.
whenPrimary :: (Ghostty :> es) => Terminal s -> a -> Eff es a -> Eff es a
whenPrimary t a act =
  getT t ActiveScreen >>= \case
    Primary -> act
    Alternate -> pure a
