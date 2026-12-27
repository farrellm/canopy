-- | The shell (DESIGN.md §1.4, §4.6, §6.1 C4): the event loop, and the
-- session that wires it to the world.
--
-- * __The loop__ ('eventLoop') takes the events a burst at a time, steps
--   'update' through each, carries out its commands ("Canopy.App.Interpret")
--   and steps the events they report before the next it read, then draws the
--   live region once for the burst. Its row has neither @IOE@ nor
--   @Concurrent@, so nothing in it can fork, or carry 'Ghostty' to another
--   thread (§4.6): that guarantee is its signature.
-- * __The feeders__ ('runSession') are threads that only turn bytes into
--   events on one bounded queue: the host's input thread (decoder and escape
--   timeout, as "Tendril.Run"'s), and each child's reader and writers, whose
--   sink is the queue (D49). The @SIGWINCH@ handler only sets a flag, and the
--   loop's host reads the size. They start before
--   'Ghostty' does, so none can reach it; and no write blocks the loop, so
--   a full queue holds back a feeder, never the owner (D28).
module Canopy.App.Run
  ( -- * The loop
    eventLoop,

    -- * A session
    Session (..),
    session,
    runSession,
  )
where

import Canopy.App.Command (Command)
import Canopy.App.Event (Event (..))
import Canopy.App.Host (Host, HostTty (..), draw, nextEvents, runHostTty)
import Canopy.App.Interpret (command, gridSize, runWatermark)
import Canopy.App.Model (Model (..), Settings (..), defaultSize, initialModel, sizeOr)
import Canopy.App.Update (update)
import Canopy.App.View (live)
import Canopy.Child (Child, runChildPty)
import Canopy.Child.Model (Launch)
import Canopy.Profile (Profile)
import Control.Concurrent (forkIO, killThread)
import Control.Concurrent.STM (TBQueue, newTBQueueIO, writeTBQueue)
import Control.Exception (IOException, bracket, throwIO, try)
import Effectful (Eff, runEff, (:>))
import GHC.Clock (getMonotonicTimeNSec)
import Ghostty.Effectful (Ghostty, runGhostty)
import Ghostty.Effectful.Error (VersionMismatch)
import Ghostty.Effectful.Terminal (Terminal, terminalConfig, withTerminal)
import System.IO.Error (userError)
import Tendril.Editor (Time, defaultPlugins, millis)
import Tendril.Editor.View (defaultTheme)
import Tendril.Effect (Completer, History, runCompleterFromHistory, runHistoryPure)
import Tendril.Run qualified as Tendril (Settings (..), defaultSettings)
import Tendril.Term.Caps (modes)
import Tendril.Term.Caps qualified as Caps
import Tendril.Term.Input (Decoder, InputEvent, decode, decoder, expire, waiting)
import Tendril.Term.Output (Reflow)
import Tendril.Term.Tty (Received (..), Tty, onResize, probe, receive, size, useModes, withRaw)

-- | Run the loop from a model and the commands it starts with, until the
-- session is over or no more events will come; the model it ends with.
eventLoop ::
  (Host :> es, Child :> es, Ghostty :> es, History :> es, Completer :> es) =>
  Terminal s ->
  (Model, [Command]) ->
  Eff es Model
eventLoop t (m0, cs0) = runWatermark (carryOut m0 cs0 [] >>= loop)
  where
    loop m = do
      draw (live m)
      if m.done
        then pure m
        else
          nextEvents >>= \case
            [] -> pure m
            evs -> steps m evs >>= loop
    steps m = \case
      [] -> pure m
      e : es -> let (m', cs) = update e m in carryOut m' cs es
    -- What the commands report is stepped before the events after.
    carryOut m cs es = do
      found <- concat <$> traverse (command t) cs
      steps m (found <> es)

-- | How a session runs.
data Session = Session
  { -- | how to drive the child
    profile :: Profile,
    -- | the child
    launch :: Launch,
    -- | the host terminal
    tty :: Tty,
    -- | how long bytes that may start a longer sequence wait for the rest,
    -- in microseconds (D37)
    escapeTimeout :: Int,
    -- | how long the startup probe waits for the host, in microseconds
    probeTimeout :: Int,
    -- | what the host does to its rows when it becomes narrower
    reflow :: Reflow,
    -- | how many events may wait for the loop before a feeder waits
    queueSize :: Natural
  }

-- | A session of the child, driven by the profile, on standard input and output, with
-- "Tendril.Run"'s defaults.
session :: Profile -> Launch -> Session
session p l =
  Session
    { profile = p,
      launch = l,
      tty = d.tty,
      escapeTimeout = d.escapeTimeout,
      probeTimeout = d.probeTimeout,
      reflow = d.reflow,
      queueSize = 1024
    }
  where
    d = Tendril.defaultSettings

-- | Run a session: the host in raw mode with the modes its probe found,
-- the feeders, the child, its terminal emulator and the loop; the model
-- the loop ended with, or the libghostty-vt that is not the one built
-- against (§4.7). Until M6.3 the history is the session's own.
runSession :: Session -> IO (Either VersionMismatch Model)
runSession s = do
  q <- newTBQueueIO s.queueSize
  overdrawn <- newTVarIO False
  winched <- newTVarIO False
  -- Back from a stop, the shell has drawn over the live region. The size may
  -- have changed too, and that wakes the loop, which draws.
  let resumed = atomically (writeTVar overdrawn True >> writeTVar winched True)
  withRaw s.tty resumed $ \raw -> do
    (caps, early, dec) <- probe raw s.probeTimeout decoder
    useModes raw (modes caps)
    t0 <- now
    -- The handler first, so that no change of size falls between the size the
    -- child starts with and the first one told.
    onResize (atomically (writeTVar winched True)) $ do
      -- With 80 by 24 for what the terminal does not say, it has a grid.
      sz <- maybe defaultSize (sizeOr defaultSize) <$> size s.tty
      grid <- maybe (throwIO (userError "canopy: no grid for the host's size")) pure (gridSize sz)
      let settings = Settings {profile = s.profile, launch = s.launch, plugins = defaultPlugins, theme = defaultTheme, widthMode = Caps.widthMode caps}
          host = HostTty {tty = s.tty, raw, events = q, winched, overdrawn, widthMode = Caps.widthMode caps, sync = Caps.sync caps, reflow = s.reflow}
      -- What was typed ahead of the probe's end goes from the input thread too:
      -- it may be more than the queue holds, and the loop has not started.
      bracket (forkIO (tellInput q t0 early >> inputThread s q dec)) killThread $ \_ ->
        runEff
          . fmap fst
          . runHistoryPure []
          . runCompleterFromHistory
          . runChildPty (atomically . writeTBQueue q . FromChild)
          . runGhostty
          $ withTerminal (terminalConfig grid) (\t -> runHostTty host (eventLoop t (initialModel settings sz)))

-- | Read and decode the host until it is gone, stamping each event with
-- when it was read.
inputThread :: Session -> TBQueue Event -> Decoder -> IO ()
inputThread s q = go
  where
    go dec =
      try @IOException (receive s.tty (if waiting dec then Just s.escapeTimeout else Nothing)) >>= \case
        Right (Bytes bs) -> next (decode bs dec)
        Right Quiet -> next (expire dec)
        _ -> atomically (writeTBQueue q HostGone)
    next (es, dec') = do
      t <- now
      tellInput q t es
      go dec'

-- | Queue what the host sent, each event in a transaction of its own: one
-- read may decode to more events than the queue holds, and a transaction
-- that writes them all could then never commit.
tellInput :: TBQueue Event -> Time -> [InputEvent] -> IO ()
tellInput q t = traverse_ (atomically . writeTBQueue q . HostInput t)

-- | Now, as the editor counts time: milliseconds on the monotonic clock.
now :: IO Time
now = millis . (`div` 1_000_000) <$> getMonotonicTimeNSec
