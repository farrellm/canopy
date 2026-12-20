{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeFamilies #-}

-- | The child as an effect (DESIGN.md §6.3): start a REPL, and send it
-- keystrokes, unechoed text and submissions. What the child does arrives as
-- 'ChildEvent's, through the sink an interpreter is given, never as the
-- result of an operation.
--
-- Two interpreters:
--
-- * 'runChildPty' runs each child on a pseudo-terminal ("Canopy.Child.Pty")
--   with threads of its own (D28). The reader reads its output, reads
--   its terminal's settings after each read, and hands both to the sink,
--   which may block: that holds the child back, never the caller. Two
--   writers, one for its terminal and one for its side channel, each take
--   what is sent from a queue and write it, so no operation writes on the
--   caller's thread, a 'sendUnechoed''s settings, write and restore are
--   never interleaved with another write, and an interrupt does not wait
--   behind a submission the child is not reading. The caller,
--   usually the owner of the event loop, may then drain the sink's queue
--   while a write it asked for waits for the child to read.
-- * 'runChildScripted' plays a script of what each child writes in reply to
--   what it is sent, and fails on anything sent that the script did not
--   expect (§11.4). It has no thread and no terminal, so a test of the
--   core through it is deterministic.
module Canopy.Child
  ( -- * The effect
    Child (..),
    spawn,
    send,
    sendUnechoed,
    submit,
    resize,

    -- * On a pseudo-terminal
    runChildPty,
    channelFrame,

    -- * Scripted
    Script (..),
    Step (..),
    Sent (..),
    ScriptError (..),
    runChildScripted,
  )
where

import Canopy.Child.Model
  ( ChildEvent (..),
    ChildFailure (..),
    ChildId (..),
    Launch,
    SpawnError,
    Termios,
  )
import Canopy.Child.Pty (Pty)
import Canopy.Child.Pty qualified as Pty
import Control.Concurrent (ThreadId, forkIOWithUnmask, killThread)
import Control.Concurrent.STM (TQueue, newTQueueIO, readTQueue, stateTVar, writeTQueue)
import Control.Exception (IOException, finally, mask_, onException, try, uninterruptibleMask_)
import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Effectful (Dispatch (..), DispatchOf, Eff, Effect, IOE, raise, (:>))
import Effectful.Dispatch.Dynamic (interpret, reinterpret)
import Effectful.Error.Static (Error, throwError)
import Effectful.Exception (bracket)
import Effectful.State.Static.Local (evalState, get, put)
import Effectful.TH (makeEffect)
import System.Posix.Process (ProcessStatus)
import Tendril.Term.Input (Size)

-- | A child process on a terminal.
data Child :: Effect where
  -- | Start a child on a terminal of the size, and name it. Its first
  -- event is its terminal's settings.
  Spawn :: Launch -> Size -> Child m (Either SpawnError ChildId)
  -- | Write to its terminal, as its keyboard: keystrokes, or what a
  -- running program reads (§6.4).
  Send :: ChildId -> ByteString -> Child m ()
  -- | Write to a cooked child's terminal with its echo off, and its
  -- newlines echoed (§7.4).
  SendUnechoed :: ChildId -> ByteString -> Child m ()
  -- | Send one submission on its side channel, as a frame
  -- ('channelFrame', §7.5). Submissions are in order among themselves, not
  -- with what is sent to its terminal.
  Submit :: ChildId -> ByteString -> Child m ()
  -- | Set its terminal's size; the kernel tells it with @SIGWINCH@.
  Resize :: ChildId -> Size -> Child m ()

type instance DispatchOf Child = Dynamic

makeEffect ''Child

-- | A submission as the side channel carries it (§7.5): its length in
-- bytes, in decimal, a newline, then the bytes.
--
-- >>> channelFrame "1 + 1"
-- "5\n1 + 1"
channelFrame :: ByteString -> ByteString
channelFrame bs = BS.concat [show (BS.length bs), "\n", bs]

-- * On a pseudo-terminal

-- | A running child: its terminal, its writers' queues, and its threads.
data Running = Running
  { pty :: Pty,
    toTerminal :: TQueue TerminalWrite,
    -- | submissions, not yet framed
    toChannel :: TQueue ByteString,
    readerThread :: ThreadId,
    -- | the terminal's and the side channel's
    writerThreads :: [ThreadId]
  }

-- | What the terminal's writer is asked to write.
data TerminalWrite
  = Echoed ByteString
  | Unechoed ByteString

-- | The children an interpreter runs, those whose terminal has hung up but
-- whose 'Ended' is not yet said, and the next one's number.
data Children = Children
  { running :: TVar (Map ChildId Running),
    ending :: TVar (Map ChildId Running),
    next :: TVar Int
  }

-- | Run children on pseudo-terminals, each with a reader and two writer
-- threads, handing their events to the sink, which is called from those
-- threads, never the caller's. A child whose terminal hangs up is closed
-- and gives 'Ended'; what is sent to it after is dropped. When the action
-- ends, every child still running is closed, which hangs it up, and is
-- killed if it outlives a second (§6.2); their threads are stopped too, so
-- the sink is not called after.
runChildPty :: (IOE :> es) => (ChildEvent -> IO ()) -> Eff (Child : es) a -> Eff es a
runChildPty sink act =
  bracket (liftIO (Children <$> newTVarIO mempty <*> newTVarIO mempty <*> newTVarIO 0)) (liftIO . stopAll) $ \cs ->
    interpret
      ( \_ -> \case
          Spawn l sz -> liftIO (start sink cs l sz)
          Send c bs -> liftIO (enqueue cs c (.toTerminal) (Echoed bs))
          SendUnechoed c bs -> liftIO (enqueue cs c (.toTerminal) (Unechoed bs))
          Submit c bs -> liftIO (enqueue cs c (.toChannel) bs)
          Resize c sz ->
            liftIO $
              lookupChild cs c
                -- One ioctl; it fails only once the terminal is closing.
                >>= traverse_ (\r -> void (try @IOException (Pty.resize r.pty sz)))
      )
      act

-- | Start a child and its threads. Masked, so it is in the map with both
-- before an exception can come between.
start :: (ChildEvent -> IO ()) -> Children -> Launch -> Size -> IO (Either SpawnError ChildId)
start sink cs l sz = mask_ $ do
  r <- Pty.spawn l sz
  forM r $ \pty -> do
    cid <- atomically (stateTVar cs.next (\n -> (ChildId n, n + 1)))
    toTerminal <- newTQueueIO
    toChannel <- newTQueueIO
    go <- newEmptyMVar
    terminalWriter <- forkIOWithUnmask $ \unmask -> unmask (writeLoop sink cid toTerminal (writeTerminal pty))
    channelWriter <- forkIOWithUnmask $ \unmask -> unmask (writeLoop sink cid toChannel (writeSubmission sink cid pty))
    -- However the reader ends (the hang-up, a sink that threw, or the
    -- interpreter stopping), the child is forgotten and its writers stopped
    -- before its terminal closes, so no write meets a closing terminal, and
    -- what is sent after is dropped.
    let finish = forget cs cid >> try @IOException (Pty.close pty)
        done = atomically (modifyTVar' cs.ending (Map.delete cid))
    readerThread <- forkIOWithUnmask $ \unmask -> flip finally done $ do
      unmask (readMVar go >> readLoop sink cid pty) `onException` finish
      st <- finish
      unmask (sink (Ended cid (rightToMaybe st)))
    let running = Running {pty, toTerminal, toChannel, readerThread, writerThreads = [terminalWriter, channelWriter]}
    atomically (modifyTVar' cs.running (Map.insert cid running))
    putMVar go ()
    pure cid

-- | Move a child whose terminal hung up from the running to the ending, so
-- that it is sent nothing more but 'stopAll' still finds it, and stop its
-- writers.
forget :: Children -> ChildId -> IO ()
forget cs cid = do
  r <- atomically $ do
    r <- stateTVar cs.running (\m -> (Map.lookup cid m, Map.delete cid m))
    for_ r (modifyTVar' cs.ending . Map.insert cid)
    pure r
  for_ r (traverse_ killThread . (.writerThreads))

lookupChild :: Children -> ChildId -> IO (Maybe Running)
lookupChild cs cid = Map.lookup cid <$> readTVarIO cs.running

-- | Queue a write for one of a running child's writers; drop it for a child
-- that has ended.
enqueue :: Children -> ChildId -> (Running -> TQueue w) -> w -> IO ()
enqueue cs cid queue w = lookupChild cs cid >>= traverse_ (\r -> atomically (writeTQueue (queue r) w))

-- | The reader: the terminal's settings at the start, then each read and
-- the settings after it when they changed, until the terminal hangs up.
-- The child's end is 'start''s to say, once its writers are stopped and its
-- terminal closed, so that no write's failure comes after it.
readLoop :: (ChildEvent -> IO ()) -> ChildId -> Pty -> IO ()
readLoop sink cid pty = do
  t0 <- settings
  for_ t0 (sink . TermiosChanged cid)
  loop t0 >>= traverse_ (sink . Failed cid . ReadFailed)
  where
    -- Fails only once close has begun, when the next read ends the loop.
    settings :: IO (Maybe Termios)
    settings = rightToMaybe <$> try @IOException (Pty.termios pty)
    loop prev =
      try @IOException (Pty.readSome pty) >>= \case
        Left e -> pure (Just (describe e))
        Right Nothing -> pure Nothing
        Right (Just bs) -> do
          sink (Output cid bs)
          settings >>= \case
            Just t | Just t /= prev -> sink (TermiosChanged cid t) >> loop (Just t)
            _ -> loop prev

-- | A writer: each write in its queue in turn, until it is stopped, which
-- is before the child's terminal closes. A failure is the child's event.
writeLoop :: (ChildEvent -> IO ()) -> ChildId -> TQueue w -> (w -> IO ()) -> IO ()
writeLoop sink cid queue write = forever $ do
  w <- atomically (readTQueue queue)
  r <- try @IOException (write w)
  whenLeft_ r (sink . Failed cid . WriteFailed . describe)

writeTerminal :: Pty -> TerminalWrite -> IO ()
writeTerminal pty = \case
  Echoed bs -> Pty.writeAll pty bs
  Unechoed bs -> Pty.writeUnechoed pty bs

-- | Write a submission's frame, or say that the child has no side channel.
writeSubmission :: (ChildEvent -> IO ()) -> ChildId -> Pty -> ByteString -> IO ()
writeSubmission sink cid pty bs = case Pty.channel pty of
  Nothing -> sink (Failed cid NoChannel)
  Just c -> Pty.writeChannel c (channelFrame bs)

-- | Stop every child's writers, then close every child at once, each waiting
-- its own grace, and stop its reader once it has exited. Never before: a
-- reader whose terminal has hung up may be in that grace already, or enter it
-- at any moment, and an exception there would cut it short. Uninterruptible,
-- so a second exception cannot leave a child running or its reader calling
-- the sink; a child that outlives its grace is killed, so the wait is short.
stopAll :: Children -> IO ()
stopAll cs = uninterruptibleMask_ $ do
  rs <- atomically $ foldMap (fmap Map.elems . readTVar) [cs.running, cs.ending]
  for_ rs (traverse_ killThread . (.writerThreads))
  dones <- forM rs $ \r -> do
    done <- newEmptyMVar
    _ <- forkIOWithUnmask $ \unmask ->
      unmask (void (try @IOException (Pty.close r.pty)) >> killThread r.readerThread) `finally` putMVar done ()
    pure done
  traverse_ takeMVar dones

-- | An IO error's description, as the child's events carry it.
describe :: IOException -> Text
describe = toText . displayException

-- * Scripted

-- | What a scripted child is sent, as the operation that sent it.
data Sent
  = Sent ByteString
  | SentUnechoed ByteString
  | Submitted ByteString
  | Resized Size
  deriving stock (Eq, Show)

-- | One step of a scripted child, played in order: what it writes, how its
-- terminal changes, its exit, and what it waits to be sent before going on.
data Step
  = -- | wait to be sent exactly this; anything else is a 'ScriptError'
    Expect Sent
  | -- | write the bytes ('Output')
    Write ByteString
  | -- | change its terminal's settings ('TermiosChanged')
    Change Termios
  | -- | exit ('Ended'); the steps after it are never played
    Exit ProcessStatus
  deriving stock (Eq, Show)

-- | What one spawn gets: a child that fails to start, or one that plays
-- its steps.
data Script
  = Fails SpawnError
  | Runs [Step]
  deriving stock (Eq, Show)

-- | How a scripted session went wrong.
data ScriptError
  = -- | a child was spawned with no script left for it
    NoScriptFor Launch
  | -- | a child was sent something its script did not expect next: what
    -- it was sent, and the step it was waiting at, if any
    Unexpected ChildId Sent (Maybe Step)
  deriving stock (Eq, Show)

-- | Run children from scripts, one for each spawn in order, handing their
-- events to the sink at once, on the caller's thread. A child plays its
-- steps up to the first 'Expect' when it starts, and on to the next each
-- time it is sent what that one expects. One that has exited drops what
-- it is sent, as on a terminal; one whose steps have run out fails on it.
runChildScripted ::
  (Error ScriptError :> es) =>
  (ChildEvent -> Eff es ()) ->
  [Script] ->
  Eff (Child : es) a ->
  Eff es a
runChildScripted sink scripts = reinterpret (evalState (scripts, Map.empty)) $ \_ -> \case
  Spawn l _ -> do
    (ss, live) <- get
    case ss of
      [] -> raise (throwError (NoScriptFor l))
      Fails e : rest -> Left e <$ put (rest, live)
      Runs steps : rest -> do
        -- An exited child stays in the map, so its size names the next.
        let cid = ChildId (Map.size live)
        left <- raise (play cid steps)
        put (rest, Map.insert cid left live)
        pure (Right cid)
  Send c bs -> received c (Sent bs)
  SendUnechoed c bs -> received c (SentUnechoed bs)
  Submit c bs -> received c (Submitted bs)
  Resize c sz -> received c (Resized sz)
  where
    received cid s = do
      (ss, live) <- get
      case Map.lookup cid live of
        Nothing -> pass
        Just Nothing -> pass
        Just (Just (Expect e : rest))
          | e == s -> do
              left <- raise (play cid rest)
              put (ss, Map.insert cid left live)
        Just (Just steps) -> raise (throwError (Unexpected cid s (viaNonEmpty head steps)))
    -- Play up to the next Expect: the steps left, or Nothing once exited.
    play cid = \case
      Write bs : rest -> sink (Output cid bs) >> play cid rest
      Change t : rest -> sink (TermiosChanged cid t) >> play cid rest
      Exit st : _ -> Nothing <$ sink (Ended cid (Just st))
      steps -> pure (Just steps)
