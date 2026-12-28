{-# LANGUAGE StrictData #-}

-- | What a driver has on the host's screen (DESIGN.md §5.6, §5.8): the live
-- region, the documents to print above it, and the host's size, behind a
-- lock, so that any thread may draw. "Tendril.Run"'s driver draws through
-- it, and so does an application with an event loop of its own.
--
-- * __Every draw reads the host's size first__ and takes a new one: after a
--   new width it returns to the live region's first row, wherever the host's
--   reflow put it ("Tendril.Term.Output"'s @resized@, D43), so a draw is at
--   the width the host has now even if nobody has heard of the resize.
-- * __A write may be refused__ (the program is stopped, or the terminal is
--   gone). The region is then taken to have nothing drawn, so the next draw
--   draws whole, and the documents the write would have printed wait for it.
--   A terminal that is gone is its reader's to report, so a write's error is
--   not thrown here.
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
    redraw,

    -- * What happened to the host
    overdrawn,
    resize,
  )
where

import Control.Concurrent.MVar (modifyMVar_)
import Control.Exception (IOException, try)
import Data.ByteString qualified as BS
import Tendril.Render.Doc (Doc)
import Tendril.Render.Grid (Grid)
import Tendril.Render.Layout (layout)
import Tendril.Term.Input (Size (..), defaultSize, sizeOr)
import Tendril.Term.Output (Reflow, Region, Sync, frame, region, resized)
import Tendril.Term.Output qualified as Output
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

-- | A host's screen, which any thread may draw on.
data Screen = Screen Display (MVar Contents)

-- | What is on the host.
data Contents = Contents
  { -- | what has been drawn of the live region
    drawn :: Region,
    -- | the live region, if there is one
    live :: Maybe Doc,
    -- | the screen's height it was drawn for, which its window depends on
    drawnFor :: Word,
    -- | documents committed and not yet written
    unprinted :: [Doc],
    hostSize :: Size
  }

-- | A screen with nothing drawn on it. The host's cursor is at the start of
-- a row, and the first draw starts there.
newScreen :: Display -> IO Screen
newScreen d = Screen d <$> newMVar Contents {drawn = region, live = Nothing, drawnFor = 0, unprinted = [], hostSize = defaultSize}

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

-- | Draw the live region again, whole.
redraw :: Screen -> IO ()
redraw s = change s id (\d c -> if isJust c.live then whole d c.live c else settle d Nothing c)

-- | Something else has drawn over the live region (a shell, while the program
-- was stopped): draw it whole where the cursor is, after what could not be
-- printed meanwhile.
overdrawn :: Screen -> IO ()
overdrawn s = change s (\c -> c {drawn = region}) (\d c -> settle d c.live c)

-- | Take a size the host told, where 'measure' does not say one. It draws
-- nothing: the next draw is at that size.
resize :: Screen -> Size -> IO ()
resize s sz = change s id (`resizeTo` sz)

-- | More documents to print.
printing :: [Doc] -> Contents -> Contents
printing docs c = c {unprinted = c.unprinted <> docs}

-- | Change what is on the screen and write what that takes, under the lock:
-- first what is so already, then the host's size, then the drawing.
change :: Screen -> (Contents -> Contents) -> (Display -> Contents -> (ByteString, Contents)) -> IO ()
change (Screen d var) already f = modifyMVar_ var $ \c0 -> do
  sz <- d.measure
  let (gone, c) = maybe ("",) (resizeTo d) sz (already c0)
      (bs, c') = f d c
      out = gone <> bs
  ok <- if BS.null out then pure True else fromRight False <$> try @IOException (d.send out)
  -- Forced, so as not to keep the contents before until the next draw.
  pure $! if ok then c' else c' {drawn = region, unprinted = c.unprinted}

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
  let (bs, r) = Output.commit d.sync (high c) (map (lay d c) c.unprinted) (lay d c <$> new) c.drawn
   in (bs, c {drawn = r, live = new, drawnFor = high c, unprinted = []})

-- | The host is this size now. A new width returns to the live region's
-- first row, so that the next frame draws whole; a new height only changes
-- the window the next frame draws.
resizeTo :: Display -> Size -> Contents -> (ByteString, Contents)
resizeTo d told c
  | isJust c.live && wide c' /= wide c =
      let (bs, r) = resized d.reflow (wide c') c.drawn in (bs, c' {drawn = r})
  | otherwise = ("", c')
  where
    c' = c {hostSize = sizeOr c.hostSize told}

-- | A document laid out at the screen's width.
lay :: Display -> Contents -> Doc -> Grid
lay d c = layout d.widthMode (offset (wide c))

-- | The host's width, in cells.
wide :: Contents -> Word
wide c = fromIntegral c.hostSize.columns

-- | The host's height, in rows.
high :: Contents -> Word
high c = fromIntegral c.hostSize.rows
