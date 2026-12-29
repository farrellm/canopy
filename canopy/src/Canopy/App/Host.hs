{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeFamilies #-}

-- | The host terminal as the event loop sees it (DESIGN.md §1.4, §5.6): the
-- next burst of events, and the screen. Two interpreters:
--
-- * 'runHostTty' reads the bounded queue every feeder writes to, and draws
--   on a terminal in raw mode through "Tendril.Term.Screen", as
--   "Tendril.Run" does: the live region as a diff of frames, commits above
--   it, and the host's reflow worked out after a resize (D43). It paces the
--   loop's frames (§12.2).
-- * 'runHostScripted' plays bursts of events from a list and records what
--   was drawn, for a test of the whole loop with no terminal (§11.4).
module Canopy.App.Host
  ( -- * The effect
    Host (..),
    Next (..),
    nextEvents,
    draw,
    commit,
    commitOutput,
    finishLine,
    alarm,

    -- * On a terminal
    HostTty,
    withHostTty,
    runHostTty,

    -- * Scripted
    Drawn (..),
    runHostScripted,
  )
where

import Canopy.App.Event (Event (..), joinOutput)
import Canopy.Session.Block (Piece (..))
import Canopy.Session.Line (Unended, addPiece, endLine, noLine)
import Control.Concurrent (forkIO, killThread)
import Control.Concurrent.STM (TBQueue, check, orElse, registerDelay, retry, swapTVar, tryReadTBQueue)
import Control.Exception (bracket, catch)
import Data.ByteString qualified as BS
import Data.Sequence ((|>))
import Effectful (Dispatch (..), DispatchOf, Eff, Effect, IOE, inject, (:>))
import Effectful.Dispatch.Dynamic (interpret, reinterpret)
import Effectful.State.Static.Local (State, evalState, modify, runState, state)
import Effectful.TH (makeEffect)
import GHC.Clock (getMonotonicTimeNSec)
import Tendril.Render.Doc (Doc)
import Tendril.Term.Input (InputEvent (..))
import Tendril.Term.Screen (Queued, Screen)
import Tendril.Term.Screen qualified as Screen

-- | What the loop does next.
data Next
  = -- | step these events, oldest first; at least one
    Events [Event]
  | -- | draw a frame: something has changed, and the last is old enough
    FrameDue
  | -- | end: no more events will come
    NoMore
  deriving stock (Eq, Show)

-- | The host terminal.
data Host :: Effect where
  -- | What is next, waiting for it, given whether something has changed
  -- since the last frame, and so whether one is to come.
  NextEvents :: Bool -> Host m Next
  -- | Draw the live region, or erase it.
  Draw :: Maybe Doc -> Host m ()
  -- | Print documents above the live region, into the host's scrollback, with
  -- the next 'Draw'.
  Commit :: [Doc] -> Host m ()
  -- | Print the child's captured output there, as it is, in order with the
  -- documents. The start of a line whose end is still to come is held back
  -- until it does, or a document or 'FinishLine' does (§7.3, D53).
  CommitOutput :: Piece -> Host m ()
  -- | Print the start of a line that is held back, if there is one: nothing
  -- will continue it.
  FinishLine :: Host m ()
  -- | Have 'NextEvents' give this event once so many microseconds have
  -- passed. There is one alarm: a new one replaces it.
  Alarm :: Int -> Event -> Host m ()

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
    winched :: TVar Bool,
    -- | what is to be printed with the next frame, oldest first, and how many
    -- bytes of output are in it
    unprinted :: IORef (Seq Queued, Int),
    -- | the start of a line, which no frame prints yet, and so is not among
    -- those bytes: the loop would wait for frames that do not lessen them
    unended :: IORef Unended,
    -- | the frame being drawn, or when the last had been
    drawer :: TVar Drawer,
    -- | the alarm, if one is set: whether it is time, and its event
    alarmed :: TVar (Maybe (TVar Bool, Event))
  }

-- | What the drawing thread is doing.
data Drawer
  = -- | nothing, since this time on the monotonic clock, in nanoseconds
    Idle Word64
  | -- | it is to print this and draw this live region
    Given (Seq Queued) (Maybe Doc)
  | -- | it is doing so
    Drawing
  | -- | it threw this, which the loop throws next
    Broken SomeException

-- | Run with a host terminal that nothing has been drawn on. What has been
-- drawn by the end of the action is on the terminal when this returns.
--
-- A frame is laid out and written by a thread of its own, so that a host
-- slower than the child, or stopped, holds back neither keys nor the child's
-- output, until more output waits than 'unprintedLimit' (§12.2, D52).
withHostTty :: Screen -> TBQueue Event -> TVar Bool -> (HostTty -> IO a) -> IO a
withHostTty screen events winched act = do
  h <- HostTty screen events winched <$> newIORef (mempty, 0) <*> newIORef noLine <*> newTVarIO (Idle 0) <*> newTVarIO Nothing
  bracket (forkIO (draws h)) killThread $ \_ -> act h <* atomically (idleSince h)

-- | The drawing thread: each frame it is given, until it is stopped or one
-- fails.
draws :: HostTty -> IO ()
draws h = go `catch` \e -> atomically (writeTVar h.drawer (Broken e))
  where
    go = forever $ do
      (docs, live) <-
        atomically $
          readTVar h.drawer >>= \case
            Given docs live -> (docs, live) <$ writeTVar h.drawer Drawing
            _ -> retry
      traverse_ (Screen.enqueue h.screen) docs
      Screen.draw h.screen live
      t <- getMonotonicTimeNSec
      atomically (writeTVar h.drawer (Idle t))

-- | Wait for the drawing thread to have nothing to do, and since when it has
-- not. Throws what it threw.
idleSince :: HostTty -> STM Word64
idleSince h =
  readTVar h.drawer >>= \case
    Idle t -> pure t
    Broken e -> throwSTM e
    _ -> retry

-- | The least time between two frames, in microseconds: a refresh of a 120 Hz
-- host (§12.2). The first change after so long is drawn at once.
frameInterval :: Int
frameInterval = 8000

-- | How much output may wait for a frame to be drawn before the loop does too,
-- in bytes.
unprintedLimit :: Int
unprintedLimit = 4_194_304

-- | The most events taken at once, so that a child that writes without end
-- does not hold back the frames, or a key behind what it wrote.
burstLimit :: Int
burstLimit = 64

-- | Run the loop's host on a terminal, drawing through tendril's
-- "Tendril.Term.Screen".
runHostTty :: (IOE :> es) => HostTty -> Eff (Host : es) a -> Eff es a
runHostTty h = interpret $ \_ -> \case
  NextEvents pending -> liftIO (next h pending)
  Draw d -> liftIO $ do
    (docs, _) <- readIORef h.unprinted
    writeIORef h.unprinted (mempty, 0)
    atomically (idleSince h >> writeTVar h.drawer (Given docs d))
  Commit ds -> liftIO (unless (null ds) finish >> traverse_ (queue 0 . Screen.Document) ds)
  CommitOutput p -> liftIO (atomicModifyIORef' h.unended (swap . addPiece p) >>= traverse_ output)
  FinishLine -> liftIO finish
  Alarm us ev -> liftIO $ do
    time <- registerDelay us
    atomically (writeTVar h.alarmed (Just (time, ev)))
  where
    finish = atomicModifyIORef' h.unended ((noLine,) . endLine) >>= traverse_ output
    output bs = queue (BS.length bs) (Screen.Output bs)
    queue n q = modifyIORef' h.unprinted (\(qs, m) -> let !m' = m + n in (qs |> q, m'))

-- | A frame, if one is to come, the last is drawn, and that was long enough
-- ago; or else the events, whichever is first.
next :: HostTty -> Bool -> IO Next
next h pending
  | pending = do
      full <- (>= unprintedLimit) . snd <$> readIORef h.unprinted
      -- When it was, if it is drawn.
      drawn <- atomically (if full then Just <$> idleSince h else (Just <$> idleSince h) `orElse` pure Nothing)
      case drawn of
        Nothing -> burst h (Just (void (idleSince h))) >>= maybe (next h pending) (pure . Events)
        Just t -> do
          passed <- subtract t <$> getMonotonicTimeNSec
          let left = frameInterval - fromIntegral (min (fromIntegral frameInterval) (passed `div` 1000))
          if full || left <= 0
            then pure FrameDue
            else registerDelay left >>= fmap (maybe FrameDue Events) . burst h . Just . (readTVar >=> check)
  | otherwise = maybe NoMore Events <$> burst h Nothing

-- | The events that have come, waiting for at least one, or for the limit if
-- there is one ('Nothing', if it is first), and the host's size
-- after them if it may have changed. The flag is cleared before the size is
-- read, so a change after the read is told by the next burst. A size the host
-- reports in its input is given to the screen and told as the screen has it,
-- so that the child and what is drawn agree on one.
burst :: HostTty -> Maybe (STM ()) -> IO (Maybe [Event])
burst h limit = do
  got <- atomically $ (Just <$> arrived) `orElse` (Nothing <$ fromMaybe broken limit)
  traverse (uncurry (told h)) got
  where
    -- With no limit, only the drawing thread's failure ends the wait.
    broken =
      readTVar h.drawer >>= \case
        Broken e -> throwSTM e
        _ -> retry
    arrived = do
      resizing <- swapTVar h.winched False
      evs <- upTo burstLimit
      rung <-
        readTVar h.alarmed >>= \case
          Just (time, ev) -> ifM (readTVar time) ([ev] <$ writeTVar h.alarmed Nothing) (pure [])
          Nothing -> pure []
      when (not resizing && null evs && null rung) retry
      pure (resizing, evs <> rung)
    upTo :: Int -> STM [Event]
    upTo n
      | n <= 0 = pure []
      | otherwise = tryReadTBQueue h.events >>= maybe (pure []) (\ev -> (ev :) <$> upTo (n - 1))

-- | A burst's events, with the host's size at their end if it may have
-- changed.
told :: HostTty -> Bool -> [Event] -> IO [Event]
told h resizing evs = do
  let (sizes, others) = joinOutput <$> partitionEithers (map reported evs)
  traverse_ (Screen.resize h.screen) sizes
  if resizing || not (null sizes)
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
  | -- | output committed, of whole lines
    Printed ByteString
  deriving stock (Eq, Show)

-- | Play bursts of events, and record what was drawn, in order. Each
-- 'nextEvents' first takes what the other feeders have (the first action,
-- such as a scripted child's events gathered by its sink), and if they have
-- nothing, the next burst; none when both are out. A frame is due after each
-- burst. An alarm is never rung.
runHostScripted :: Eff es [Event] -> [[Event]] -> Eff (Host : es) a -> Eff es (a, [Drawn])
runHostScripted feeders bursts act = do
  ((a, _), ds) <-
    reinterpret
      (runState [] . runState bursts . evalState noLine)
      ( \_ -> \case
          NextEvents True -> pure FrameDue
          NextEvents False ->
            inject feeders >>= \case
              [] -> state @[[Event]] $ \case
                [] -> (NoMore, [])
                b : rest -> (Events b, rest)
              evs -> pure (Events evs)
          Draw d -> modify @[Drawn] (Live d :)
          Commit docs -> unless (null docs) finish >> modify @[Drawn] (Committed docs :)
          CommitOutput p -> state (addPiece p) >>= traverse_ printed
          FinishLine -> finish
          Alarm _ _ -> pass
      )
      act
  pure (a, reverse ds)
  where
    finish :: (State Unended :> es', State [Drawn] :> es') => Eff es' ()
    finish = state ((,noLine) . endLine) >>= traverse_ printed
    printed :: (State [Drawn] :> es') => ByteString -> Eff es' ()
    printed bs = modify (Printed bs :)
