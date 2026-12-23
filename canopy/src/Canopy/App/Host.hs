{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeFamilies #-}

-- | The host terminal as the event loop sees it (DESIGN.md §1.4, §5.6): the
-- next burst of events, and the screen. Two interpreters:
--
-- * 'runHostTty' reads the bounded queue every feeder writes to, and draws
--   on a terminal in raw mode through "Tendril.Term.Output", as
--   "Tendril.Run" does: the live region as a diff of frames, commits above
--   it, and the host's reflow worked out after a resize (D43).
-- * 'runHostScripted' plays bursts of events from a list and records what
--   was drawn, for a test of the whole loop with no terminal (§11.4).
module Canopy.App.Host
  ( -- * The effect
    Host (..),
    nextEvents,
    draw,
    commit,

    -- * On a terminal
    HostTty (..),
    runHostTty,

    -- * Scripted
    Drawn (..),
    runHostScripted,
  )
where

import Canopy.App.Event (Event (..))
import Canopy.App.Model (defaultSize, sizeOr)
import Control.Concurrent.STM (TBQueue, flushTBQueue, retry, swapTVar)
import Control.Exception (IOException)
import Data.ByteString qualified as BS
import Effectful (Dispatch (..), DispatchOf, Eff, Effect, IOE, inject, (:>))
import Effectful.Dispatch.Dynamic (reinterpret)
import Effectful.Exception (try)
import Effectful.State.Static.Local (State, evalState, get, modify, put, runState, state)
import Effectful.TH (makeEffect)
import Tendril.Render.Doc (Doc)
import Tendril.Render.Grid (Grid)
import Tendril.Render.Layout (layout)
import Tendril.Term.Input (Size (..))
import Tendril.Term.Output (Reflow, Region, Sync, frame, region, resized)
import Tendril.Term.Output qualified as Output
import Tendril.Term.Tty (Raw, Tty, size, write)
import Tendril.Text.Units (offset)
import Tendril.Text.Width (WidthMode)

-- | The host terminal.
data Host :: Effect where
  -- | The events that have come, oldest first, waiting for at least one;
  -- none when no more will come.
  NextEvents :: Host m [Event]
  -- | Draw the live region, or erase it.
  Draw :: Maybe Doc -> Host m ()
  -- | Print documents above the live region, into the host's scrollback. The
  -- live region is erased for them, and shown again by the next 'Draw'.
  Commit :: [Doc] -> Host m ()

type instance DispatchOf Host = Dynamic

makeEffect ''Host

-- * On a terminal

-- | A host terminal in raw mode, and the queue its feeders write to.
data HostTty = HostTty
  { tty :: Tty,
    raw :: Raw,
    events :: TBQueue Event,
    -- | set when the host's size may have changed: the next burst ends with
    -- the size as it is then. A signal sets it and never waits, and however
    -- many come before the loop looks are one resize
    winched :: TVar Bool,
    -- | set when something else has drawn over the live region (a shell,
    -- while canopy was stopped): the next draw takes it to have nothing
    -- drawn, and draws whole where the cursor is
    overdrawn :: TVar Bool,
    widthMode :: WidthMode,
    sync :: Sync,
    -- | what the host does to its rows when it becomes narrower
    reflow :: Reflow
  }

-- | What is on the host.
data Screen = Screen
  { -- | what has been drawn of the live region
    drawn :: Region,
    -- | the live region, if one is shown, and the screen's height it was
    -- drawn for, which its window depends on
    shownDoc :: Maybe (Word, Doc),
    -- | documents committed but not yet written: a write refused while canopy
    -- was stopping leaves them to the next draw
    unprinted :: [Doc],
    -- | the host's size
    hostSize :: Size
  }

-- | The host's width, in cells.
wide :: Screen -> Word
wide sc = fromIntegral sc.hostSize.columns

-- | The host's height, in rows.
high :: Screen -> Word
high sc = fromIntegral sc.hostSize.rows

-- | Run the loop's host on a terminal. Each draw reads the terminal's size
-- first and takes a new one, returning to the live region's first row
-- wherever the host's reflow put it; a write the terminal refuses leaves
-- the region with nothing drawn, so the next frame draws whole, after the
-- documents that write would have printed.
runHostTty :: (IOE :> es) => HostTty -> Eff (Host : es) a -> Eff es a
runHostTty h =
  reinterpret
    (evalState Screen {drawn = region, shownDoc = Nothing, unprinted = [], hostSize = defaultSize})
    ( \_ -> \case
        NextEvents -> liftIO (burst h)
        Draw Nothing -> onScreen h (commitScreen h)
        Draw (Just d) -> onScreen h (drawScreen h d)
        Commit ds -> do
          modify (\sc -> sc {unprinted = sc.unprinted <> ds})
          onScreen h (commitScreen h)
    )

-- | The events that have come, waiting for at least one, and the host's size
-- after them if it may have changed. The flag is cleared before the size is
-- read, so a change after the read is told by the next burst. An output that
-- is no terminal has no size, and tells one of 0, which keeps the one before:
-- the loop must still wake, to draw again after a stop.
burst :: HostTty -> IO [Event]
burst h = do
  (resizing, evs) <- atomically $ do
    resizing <- swapTVar h.winched False
    evs <- flushTBQueue h.events
    when (not resizing && null evs) retry
    pure (resizing, evs)
  if resizing
    then (\sz -> evs <> [HostResized (fromMaybe (Size 0 0 0 0) sz)]) <$> size h.tty
    else pure evs

-- | Change the screen and write what that takes.
onScreen :: (IOE :> es) => HostTty -> (Screen -> (ByteString, Screen)) -> Eff (State Screen : es) ()
onScreen h f = do
  over <- atomically (swapTVar h.overdrawn False)
  sc0 <- (\sc -> if over then sc {drawn = region} else sc) <$> get
  sz <- liftIO (size h.tty)
  let (gone, sc) = maybe ("", sc0) (resizeScreen h sc0) sz
      (bs, sc') = f sc
      out = gone <> bs
  ok <- if BS.null out then pure True else fromRight False <$> try @IOException (liftIO (write h.raw out))
  put (if ok then sc' else sc' {drawn = region, unprinted = sc.unprinted})

-- | A document laid out at the screen's width.
lay :: HostTty -> Screen -> Doc -> Grid
lay h sc = layout h.widthMode (offset (wide sc))

-- | Draw over the region: the bytes, and the screen with the region they
-- leave.
onRegion :: (Region -> (ByteString, Region)) -> Screen -> (ByteString, Screen)
onRegion f sc = let (bs, r) = f sc.drawn in (bs, sc {drawn = r})

-- | The live region drawn. One already shown is not laid out again: a burst
-- of the child's output need not change it.
drawScreen :: HostTty -> Doc -> Screen -> (ByteString, Screen)
drawScreen h d sc
  | not (null sc.unprinted) =
      let (printed, sc') = commitScreen h sc
          (live, sc'') = drawScreen h d sc'
       in (printed <> live, sc'')
  | isJust sc.drawn.shown && sc.shownDoc == Just (high sc, d) = ("", sc)
  | otherwise = onRegion (frame h.sync (high sc) (lay h sc d)) sc {shownDoc = Just (high sc, d)}

-- | The live region erased, and the documents not yet printed where it was. It is not
-- drawn again here: the loop draws it once after each burst, as it is then,
-- and drawing the one before first would scroll the host for its rows.
commitScreen :: HostTty -> Screen -> (ByteString, Screen)
commitScreen h sc =
  onRegion (Output.commit h.sync (high sc) (map (lay h sc) sc.unprinted) Nothing) sc {shownDoc = Nothing, unprinted = []}

-- | The host is this size now. A new width returns to the live region's
-- first row (D43).
resizeScreen :: HostTty -> Screen -> Size -> (ByteString, Screen)
resizeScreen h sc sz =
  let sc' = sc {hostSize = sizeOr sc.hostSize sz}
   in case sc.shownDoc of
        Just _ | wide sc' /= wide sc -> onRegion (resized h.reflow (wide sc')) sc'
        _ -> ("", sc')

-- * Scripted

-- | What a scripted host was asked to draw.
data Drawn
  = -- | the live region, or its erasure
    Live (Maybe Doc)
  | -- | documents committed
    Committed [Doc]
  deriving stock (Eq, Show)

-- | Play bursts of events, and record what was drawn, in order. Each
-- 'nextEvents' first takes what the other feeders have (the first action,
-- such as a scripted child's events gathered by its sink), and if they have
-- nothing, the next burst; none when both are out.
runHostScripted :: Eff es [Event] -> [[Event]] -> Eff (Host : es) a -> Eff es (a, [Drawn])
runHostScripted feeders bursts act = do
  ((a, _), ds) <-
    reinterpret
      (runState [] . runState bursts)
      ( \_ -> \case
          NextEvents ->
            inject feeders >>= \case
              [] -> state @[[Event]] $ \case
                [] -> ([], [])
                b : rest -> (b, rest)
              evs -> pure evs
          Draw d -> modify @[Drawn] (Live d :)
          Commit docs -> modify @[Drawn] (Committed docs :)
      )
      act
  pure (a, reverse ds)
