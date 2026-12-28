{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeFamilies #-}

-- | The host terminal as the event loop sees it (DESIGN.md §1.4, §5.6): the
-- next burst of events, and the screen. Two interpreters:
--
-- * 'runHostTty' reads the bounded queue every feeder writes to, and draws
--   on a terminal in raw mode through "Tendril.Term.Screen", as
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
import Control.Concurrent.STM (TBQueue, flushTBQueue, retry, swapTVar)
import Effectful (Dispatch (..), DispatchOf, Eff, Effect, IOE, inject, (:>))
import Effectful.Dispatch.Dynamic (interpret, reinterpret)
import Effectful.State.Static.Local (modify, runState, state)
import Effectful.TH (makeEffect)
import Tendril.Render.Doc (Doc)
import Tendril.Term.Input (InputEvent (..))
import Tendril.Term.Screen (Screen)
import Tendril.Term.Screen qualified as Screen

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
  { -- | what is drawn on it, and its size
    screen :: Screen,
    events :: TBQueue Event,
    -- | set when the host's size may have changed: the next burst ends with
    -- the size as it is then. A signal sets it and never waits, and however
    -- many come before the loop looks are one resize
    winched :: TVar Bool
  }

-- | Run the loop's host on a terminal, drawing through tendril's
-- "Tendril.Term.Screen".
runHostTty :: (IOE :> es) => HostTty -> Eff (Host : es) a -> Eff es a
runHostTty h = interpret $ \_ -> \case
  NextEvents -> liftIO (burst h)
  Draw d -> liftIO (Screen.draw h.screen d)
  -- The live region is not drawn again here: the loop draws it once after
  -- each burst, as it is then, and drawing the one before first would scroll
  -- the host for its rows.
  Commit ds -> liftIO (Screen.release h.screen ds)

-- | The events that have come, waiting for at least one, and the host's size
-- after them if it may have changed. The flag is cleared before the size is
-- read, so a change after the read is told by the next burst. A size the host
-- reports in its input is given to the screen and told as the screen has it,
-- so that the child and what is drawn agree on one.
burst :: HostTty -> IO [Event]
burst h = do
  (resizing, evs) <- atomically $ do
    resizing <- swapTVar h.winched False
    evs <- flushTBQueue h.events
    when (not resizing && null evs) retry
    pure (resizing, evs)
  let (told, others) = partitionEithers (map reported evs)
  traverse_ (Screen.resize h.screen) told
  if resizing || not (null told)
    then (\sz -> others <> [HostResized sz]) <$> Screen.hostSize h.screen
    else pure others
  where
    reported = \case
      HostInput _ (Resize sz) -> Left sz
      ev -> Right ev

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
