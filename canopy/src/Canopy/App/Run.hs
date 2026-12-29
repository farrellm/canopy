-- | The shell (DESIGN.md §1.4, §4.6, §6.1 C4): the event loop, and the
-- session that wires it to the world.
--
-- * __The loop__ ('eventLoop') takes the events a burst at a time, steps
--   'update' through each, carries out its commands ("Canopy.App.Interpret")
--   and steps the events they report before the next it read. It draws when
--   its host says a frame is due, so that output faster than the host
--   refreshes is one frame for many bursts (§12.2). Its row has neither @IOE@ nor
--   @Concurrent@, so nothing in it can fork, or carry 'Ghostty' to another
--   thread (§4.6): that guarantee is its signature.
-- * __The feeders__ ('runSession') are threads that only turn bytes into
--   events on one bounded queue: the host's input thread
--   ("Tendril.Term.Tty"'s @listen@), and each child's reader and writers, whose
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
import Canopy.App.Host (Host, Next (..), draw, nextEvents, runHostTty, withHostTty)
import Canopy.App.Interpret (childFrame, command, gridSize, releaseLine, withChildScreen)
import Canopy.App.Model (Model (..), Settings (..), initialModel)
import Canopy.App.Update (update)
import Canopy.App.View (showing, view)
import Canopy.Child (Child, runChildPty)
import Canopy.Child.Model (Launch)
import Canopy.Profile (Profile)
import Control.Concurrent (forkIO, killThread)
import Control.Concurrent.STM (TBQueue, newTBQueueIO, writeTBQueue)
import Control.Exception (bracket, throwIO)
import Effectful (Eff, runEff, (:>))
import Ghostty.Effectful (Ghostty, runGhostty)
import Ghostty.Effectful.Error (VersionMismatch)
import Ghostty.Effectful.Terminal (Terminal, terminalConfig, withTerminal)
import System.IO.Error (userError)
import Tendril.Editor (Time, defaultPlugins)
import Tendril.Editor.View (defaultTheme)
import Tendril.Effect (Completer, History, runCompleterFromHistory, runHistoryPure)
import Tendril.Run qualified as Tendril (Settings (..), defaultSettings)
import Tendril.Term.Caps qualified as Caps
import Tendril.Term.Input (InputEvent)
import Tendril.Term.Output (Reflow)
import Tendril.Term.Screen qualified as Screen
import Tendril.Term.Session (withScreen)
import Tendril.Term.Tty (Tty, listen, now, onResize)

-- | Run the loop from a model and the commands it starts with, until the
-- session is over or no more events will come; the model it ends with.
eventLoop ::
  (Host :> es, Child :> es, Ghostty :> es, History :> es, Completer :> es) =>
  Terminal s ->
  (Model, [Command]) ->
  Eff es Model
eventLoop t (m0, cs0) = withChildScreen t $ \rs -> do
  let -- Whether something has changed since the last frame.
      loop changed m
        | m.done = m <$ (releaseLine t >> frame m)
        | otherwise =
            nextEvents changed >>= \case
              Events evs -> steps m evs >>= loop True
              FrameDue -> frame m >> loop False m
              NoMore -> pure m
      frame m = childFrame t rs (showing m) >>= draw . view m
  carryOut m0 cs0 [] >>= loop True
  where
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
  winched <- newTVarIO False
  -- The size may have changed while canopy was stopped, or while the loop was
  -- not looking, which the child is to hear of from the loop.
  let resized = atomically (writeTVar winched True)
  withScreen s.tty s.probeTimeout s.reflow resized $ \caps screen early dec -> do
    t0 <- now
    -- The handler first, so that no change of size falls between the size the
    -- child starts with and the first one told.
    onResize resized $ do
      -- With 80 by 24 for what the terminal does not say, it has a grid.
      sz <- Screen.hostSize screen
      grid <- maybe (throwIO (userError "canopy: no grid for the host's size")) pure (gridSize sz)
      let settings = Settings {profile = s.profile, launch = s.launch, plugins = defaultPlugins, theme = defaultTheme, widthMode = Caps.widthMode caps}
      -- What was typed ahead of the probe's end goes from the input thread too:
      -- it may be more than the queue holds, and the loop has not started.
      bracket (forkIO (tellInput q t0 early >> listen s.tty s.escapeTimeout (tellInput q) dec >> atomically (writeTBQueue q HostGone))) killThread $ \_ ->
        withHostTty screen q winched $ \host ->
          runEff
            . fmap fst
            . runHistoryPure []
            . runCompleterFromHistory
            . runChildPty (atomically . writeTBQueue q . FromChild)
            . runGhostty
            $ withTerminal (terminalConfig grid) (\t -> runHostTty host (eventLoop t (initialModel settings sz)))

-- | Queue what the host sent, each event in a transaction of its own: one
-- read may decode to more events than the queue holds, and a transaction
-- that writes them all could then never commit.
tellInput :: TBQueue Event -> Time -> [InputEvent] -> IO ()
tellInput q t = traverse_ (atomically . writeTBQueue q . HostInput t)
