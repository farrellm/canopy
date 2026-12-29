{-# LANGUAGE StrictData #-}

-- | What a driver has on the host's screen (DESIGN.md §5.6, §5.8): the live
-- region and the documents to print above it, behind a lock, so that any
-- thread may draw, and the host's size, which is not behind it, so that a host
-- slow to take a draw holds back nobody who asks for the size. "Tendril.Run"'s
-- driver draws through it, and so does an application with an event loop of
-- its own.
--
-- * __Every draw reads the host's size first__ and takes a new one: after a
--   new width it returns to the live region's first row, wherever the host's
--   reflow put it ("Tendril.Term.Output"'s @resized@, D43), so a draw is at
--   the width the host has now even if nobody has heard of the resize.
-- * __A write may be refused__ (the program is stopped) __or fail__. The
--   region is then taken to have nothing drawn, so the next draw draws whole,
--   and the documents the write would have printed wait for it, unless the
--   terminal is gone for good ("Tendril.Term.Tty"'s @hungUp@): no draw will
--   print them, so they are dropped. That it is gone is its reader's to
--   report, so a write's error is not thrown here.
--
-- It touches no terminal itself: its 'Display' says how.
module Tendril.Term.Screen
  ( Display (..),
    Screen,
    newScreen,

    -- * Drawing
    draw,
    commit,
    release,
    enqueue,
    Queued (..),
    redraw,

    -- * What happened to the host
    overdrawn,
    resize,
    hostSize,
  )
where

import Control.Concurrent.MVar (modifyMVar_)
import Control.Exception (IOException, try)
import Data.ByteString qualified as BS
import Data.Sequence qualified as Seq
import Tendril.Render.Doc (Doc)
import Tendril.Render.Grid (Grid)
import Tendril.Render.Layout (layout)
import Tendril.Term.Input (Size (..), defaultSize, sizeOr)
import Tendril.Term.Output (Printed (..), Reflow, Region, Sync, frame, region, resized)
import Tendril.Term.Output qualified as Output
import Tendril.Term.Tty (hungUp)
import Tendril.Text.Units (offset)
import Tendril.Text.Width (WidthMode)

-- | The host, as far as drawing on it goes.
data Display = Display
  { -- | its size now, if it says ("Tendril.Term.Tty"'s @size@)
    measure :: IO (Maybe Size),
    -- | write a frame, or say that it was not written ("Tendril.Term.Tty"'s
    -- @write@)
    send :: ByteString -> IO Bool,
    -- | how it measures text
    widthMode :: WidthMode,
    sync :: Sync,
    -- | what it does to its rows when it becomes narrower
    reflow :: Reflow
  }

-- | A host's screen, which any thread may draw on: how, the host's size as of
-- the last draw or 'resize', and what is on it, which is locked while a draw is
-- written.
data Screen = Screen Display (IORef Size) (MVar Contents)

-- | What is on the host.
data Contents = Contents
  { -- | what has been drawn of the live region
    drawn :: Region,
    -- | the live region, if there is one
    live :: Maybe Doc,
    -- | the screen's height it was drawn for, which its window depends on
    drawnFor :: Word,
    -- | what was committed and not yet written, oldest first
    unprinted :: Seq Queued,
    -- | the host's size, as of the last draw
    known :: Size
  }

-- | What waits to be printed above the live region.
data Queued
  = -- | a document, laid out at the width the host has when it is printed
    Document Doc
  | -- | text in VT, sent as it is ("Tendril.Term.Output"'s 'Verbatim', which
    -- says what it may hold)
    Output ByteString
  deriving stock (Eq, Show)

-- | A screen with nothing drawn on it. The host's cursor is at the start of
-- a row, and the first draw starts there.
newScreen :: Display -> IO Screen
newScreen d = Screen d <$> newIORef defaultSize <*> newMVar Contents {drawn = region, live = Nothing, drawnFor = 0, unprinted = mempty, known = defaultSize}

-- | Make this the live region, or erase it. One already shown is not laid
-- out again.
draw :: Screen -> Maybe Doc -> IO ()
draw s new = change s id (`settle` new)

-- | Print documents above the live region, which is drawn again below them
-- in the same write.
commit :: Screen -> [Doc] -> IO ()
commit s docs = change s (printing docs) (\d c -> settle d c.live c)

-- | Print documents in place of the live region, which is no longer one: its
-- input is done, or the caller is about to draw it as it is after them.
release :: Screen -> [Doc] -> IO ()
release s docs = change s (printing docs) (`settle` Nothing)

-- | Print this with the next draw, above the live region that draw is given.
-- Nothing is written now, so output that comes faster than the caller draws
-- is one write for each draw.
enqueue :: Screen -> Queued -> IO ()
enqueue (Screen _ _ var) q = modifyMVar_ var $ \c -> pure $! c {unprinted = c.unprinted Seq.|> q}

-- | Draw the live region again, whole.
redraw :: Screen -> IO ()
redraw s = change s id (\d c -> if isJust c.live then whole d c.live c else settle d Nothing c)

-- | Something else has drawn over the live region (a shell, while the program
-- was stopped): draw it whole where the cursor is, after what could not be
-- printed meanwhile.
overdrawn :: Screen -> IO ()
overdrawn s = change s (\c -> c {drawn = region}) (\d c -> settle d c.live c)

-- | Take a size the host told, for what 'measure' does not say: a report may
-- be older than what is measured now. It draws nothing, and does not wait for a
-- draw that is being written: the next draw is at that size.
resize :: Screen -> Size -> IO ()
resize s told = void (learn s (Just told))

-- | The host's size now, which the next draw is at: what 'measure' says, for
-- what it does not say what the host told ('resize'), and 80 by 24 for what
-- neither has. It does not wait for a draw that is being written.
hostSize :: Screen -> IO Size
hostSize s = learn s Nothing

-- | More documents to print.
printing :: [Doc] -> Contents -> Contents
printing docs c = c {unprinted = c.unprinted <> Seq.fromList (map Document docs)}

-- | Change what is on the screen and write what that takes, under the lock:
-- first what is so already, then the host's size, then the drawing.
change :: Screen -> (Contents -> Contents) -> (Display -> Contents -> (ByteString, Contents)) -> IO ()
change s@(Screen d _ var) already f = modifyMVar_ var $ \c0 -> do
  sz <- learn s Nothing
  let (gone, c) = resizeTo d sz (already c0)
      (bs, c') = f d c
      out = gone <> bs
  sent <- if BS.null out then pure (Right True) else try @IOException (d.send out)
  -- Forced, so as not to keep the contents before until the next draw.
  pure $! case sent of
    Right True -> c'
    Left e | hungUp e -> c' {drawn = region, unprinted = mempty}
    _ -> c' {drawn = region, unprinted = c.unprinted}

-- | The host's size: what it measures, over what it has just told, over what
-- was known, which it now is.
learn :: Screen -> Maybe Size -> IO Size
learn (Screen d size _) told = do
  measured <- d.measure
  atomicModifyIORef' size $ \known ->
    let now = foldl' sizeOr known (catMaybes [told, measured]) in (now, now)

-- | The documents not yet printed, printed, and then this live region. With
-- none to print, only what differs from the live region before is drawn.
settle :: Display -> Maybe Doc -> Contents -> (ByteString, Contents)
settle d new c
  | not (null c.unprinted) = whole d new c
  | otherwise = case new of
      Nothing
        | isJust c.drawn.shown -> whole d Nothing c
        | otherwise -> ("", c {live = Nothing})
      Just doc
        | isJust c.drawn.shown && c.live == new && c.drawnFor == high c -> ("", c)
        | otherwise ->
            let (bs, r) = frame d.sync (high c) (lay d c doc) c.drawn
             in (bs, c {drawn = r, live = new, drawnFor = high c})

-- | The live region before erased, the documents not yet printed where it
-- was, and this one drawn whole below them.
whole :: Display -> Maybe Doc -> Contents -> (ByteString, Contents)
whole d new c =
  let (bs, r) = Output.commit d.sync (high c) (map printed (toList c.unprinted)) (lay d c <$> new) c.drawn
   in (bs, c {drawn = r, live = new, drawnFor = high c, unprinted = mempty})
  where
    printed = \case
      Document doc -> Cells (lay d c doc)
      Output vt -> Verbatim vt

-- | The host is this size now. A new width returns to the live region's
-- first row, so that the next frame draws whole; a new height only changes
-- the window the next frame draws.
resizeTo :: Display -> Size -> Contents -> (ByteString, Contents)
resizeTo d sz c
  | isJust c.live && wide c' /= wide c =
      let (bs, r) = resized d.reflow (wide c') c.drawn in (bs, c' {drawn = r})
  | otherwise = ("", c')
  where
    c' = c {known = sz}

-- | A document laid out at the screen's width.
lay :: Display -> Contents -> Doc -> Grid
lay d c = layout d.widthMode (offset (wide c))

-- | The host's width, in cells.
wide :: Contents -> Word
wide c = fromIntegral c.known.columns

-- | The host's height, in rows.
high :: Contents -> Word
high c = fromIntegral c.known.rows
