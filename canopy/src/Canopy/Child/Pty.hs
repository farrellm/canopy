{-# LANGUAGE DuplicateRecordFields #-}

-- | The child's pseudo-terminal (DESIGN.md §6.2): a REPL started on a real
-- terminal, because REPLs behave differently on a pipe.
--
-- The child is started with @posix_spawn@, never @fork@, as the leader of a
-- new session whose controlling terminal is the slave, with every signal at
-- its default and none blocked: an ignored signal and the mask survive
-- @exec@, and canopy may have been started with some ignored (a shell's @&@
-- ignores @SIGINT@, which would make the child deaf to Ctrl-C). Its fds 0, 1
-- and 2 are the slave, and nothing else is open in it but, for a profile
-- that submits on a side channel (§7.5), the read end of a pipe as fd 3,
-- whose write end canopy holds with the master. Canopy never holds
-- the slave open. The child is reaped once its pidfd is readable, which a thread
-- waits for through GHC's IO manager, holding no OS thread; the spawn sets
-- @SIGCHLD@ to its default if canopy was started with it ignored, which
-- would let the kernel reap the child, and its status, first.
--
-- Every use of the master and the side channel holds 'close' off until it
-- ends, and none begins once 'close' has, so none reaches a descriptor
-- number the system has since given to something else. The child is killed
-- through its pidfd, which cannot reach another process that reuses its
-- pid, and which the reaper closes only under the same lock as the kill.
--
-- The child's termios are read from the master ('termios'), which is how
-- canopy knows whether the child runs its own line editor or reads cooked
-- lines, and whether it turned echo off (§6.4, §7.4).
--
-- This is the engine: plain 'IO', no thread of its own but the one that
-- reaps the child. "Canopy.Child" puts a reader and two writer threads on
-- it (D28).
module Canopy.Child.Pty
  ( -- * Starting
    Launch (..),
    SpawnError (..),
    Pty,
    spawn,
    withPty,
    close,

    -- * The child
    processId,
    awaitExit,
    exitStatus,

    -- * The terminal
    readSome,
    writeAll,
    writeUntil,
    writeUnechoed,
    sendInterrupt,
    resize,
    Termios (..),
    termios,
    foreground,

    -- * The side channel
    Channel,
    channel,
    writeChannel,
    closeChannel,
  )
where

import Canopy.Child.Model (Launch (..), SpawnError (..), Termios (..))
import Canopy.Child.Paste (Paste (..), afterWrite, noPaste)
import Canopy.Ffi.Pty qualified as Ffi
import Control.Concurrent (forkIO, modifyMVar_, threadWaitRead, withMVar)
import Control.Exception (bracket, bracket_, finally, mask, mask_, onException, throwIO, try, uninterruptibleMask_)
import Data.ByteString qualified as BS
import Data.Ord (clamp)
import Foreign.C.Error (Errno (..), eAGAIN, eBADF, eINTR, eIO, errnoToIOError)
import Foreign.C.Types (CInt)
import GHC.Conc (closeFdWith, orElse, registerDelay, retry, threadWaitReadSTM, threadWaitWriteSTM)
import GHC.IO.Exception (IOException (..))
import System.Posix.IO (closeFd)
import System.Posix.IO.ByteString (fdWrite)
import System.Posix.Process (ProcessStatus, getProcessStatus)
import System.Posix.Signals (sigKILL)
import System.Posix.Terminal
  ( ControlCharacter (..),
    TerminalAttributes,
    TerminalMode (..),
    controlChar,
    getTerminalAttributes,
    getTerminalProcessGroupID,
    terminalMode,
    withMode,
    withoutMode,
  )
import System.Posix.Types (Fd (..), ProcessGroupID, ProcessID)
import System.Timeout (timeout)
import Tendril.Term.Input (Size (..))

-- | A child on a pseudo-terminal.
data Pty = Pty
  { master :: Fd,
    pid :: ProcessID,
    -- | the child's pidfd, which the reaper waits on and 'close' kills it
    -- through; 'Nothing' once the reaper has closed it, after the reap
    pidfd :: MVar (Maybe Fd),
    side :: Maybe Channel,
    -- | what 'readSome' reads into, one read at a time
    buffer :: MVar Ffi.ReadBuffer,
    -- | the 'writeUnechoed' under way, if one is
    unechoed :: IORef Unechoed,
    -- | the bracketed paste the terminal's writes have left open, if one is
    paste :: IORef Paste,
    -- | filled once, by the thread that reaps the child
    exit :: MVar (Either IOException ProcessStatus),
    -- | the master's and the side channel's
    fds :: Guard
  }

-- | The settings from before the 'writeUnechoed' under way, if one is, and a
-- number that changes as each begins and ends. 'termios' reads it on both
-- sides of the settings, and again if it changed, so it needs no lock, which
-- would allocate at every read (§12.3).
data Unechoed = Unechoed !Int !(Maybe TerminalAttributes)

-- | The write end of a child's side channel (§7.5), under its 'Pty''s
-- guard; 'Nothing' once it is closed. A write holds the lock until it ends.
data Channel = Channel Guard (MVar (Maybe Fd))

-- | What keeps a 'Pty''s descriptors open while they are used: how many
-- uses are under way, and whether 'close' has begun. 'close' waits for the
-- uses under way to end before it closes them, and no use begins after.
data Guard = Guard
  { users :: TVar Int,
    closing :: TVar Bool
  }

-- | Run the action, which uses the descriptors, unless 'close' has begun.
using :: Guard -> IO a -> IO (Maybe a)
using g act = mask $ \restore -> do
  ok <- atomically $ do
    c <- readTVar g.closing
    unless c (modifyTVar' g.users (+ 1))
    pure (not c)
  if ok
    then (Just <$> restore act) `finally` atomically (modifyTVar' g.users (subtract 1))
    else pure Nothing

-- | Run the action, which uses the descriptors, as the function named;
-- throws @EBADF@ once 'close' has begun.
usingOpen :: String -> Guard -> IO a -> IO a
usingOpen name g act = using g act >>= maybe (throwIO (closed name)) pure

-- | What ended a wait for a descriptor.
data Wait = Closing | Stopped | Ready

-- | Wait, while 'using' the descriptor, until 'close' has begun, the
-- transaction succeeds or the descriptor is ready, the first of these that
-- holds.
ready :: Guard -> STM () -> (Fd -> IO (STM (), IO ())) -> Fd -> IO Wait
ready g stop register fd = bracket (register fd) snd (waitFor g stop . fst)

-- | Wait until 'close' has begun, or the first or the second transaction
-- succeeds, the first of these that holds.
waitFor :: Guard -> STM () -> STM () -> IO Wait
waitFor g stop isReady =
  atomically $
    (Closing <$ (readTVar g.closing >>= \c -> unless c retry))
      `orElse` (Stopped <$ stop)
      `orElse` (Ready <$ isReady)

-- | Whether the transaction succeeds now.
holds :: STM () -> IO Bool
holds t = atomically ((True <$ t) `orElse` pure False)

-- | What a use of a closed 'Pty' throws: @EBADF@.
closed :: String -> IOException
closed name = errnoToIOError ("Canopy.Child.Pty." <> name) eBADF Nothing Nothing

-- | Start a child on a new pseudo-terminal of the size given, with @IUTF8@
-- set (a cooked child's line discipline erases a whole UTF-8 character only
-- with it). A thread waits for its exit ('awaitExit'). The caller must
-- 'close' it; 'withPty' does. Masked, so an asynchronous exception cannot
-- come between the child's start and the 'Pty' that holds it.
spawn :: Launch -> Size -> IO (Either SpawnError Pty)
spawn s sz = mask_ $ do
  r <-
    Ffi.spawn
      s.program
      s.arguments
      [k <> "=" <> v | (k, v) <- s.environment]
      s.directory
      (winsize sz)
      s.sideChannel
  case r of
    Left e@(Errno c) ->
      pure . Left $
        SpawnError {program = s.program, directory = s.directory, errno = c, reason = describe e}
    Right sp -> do
      exit <- newEmptyMVar
      pidfd <- newMVar (Just sp.pidfd)
      _ <- forkIO (reap sp.pid sp.pidfd pidfd >>= putMVar exit)
      fds <- Guard <$> newTVarIO 0 <*> newTVarIO False
      buffer <- newMVar =<< Ffi.newReadBuffer readSize
      unechoed <- newIORef (Unechoed 0 Nothing)
      paste <- newIORef noPaste
      side <- traverse (fmap (Channel fds) . newMVar . Just) sp.channel
      pure . Right $
        Pty
          { master = sp.master,
            pid = sp.pid,
            pidfd,
            side,
            buffer,
            unechoed,
            paste,
            exit,
            fds
          }

-- | Start a child, run the action with it, and 'close' it after, however
-- the action ends.
withPty :: Launch -> Size -> (Pty -> IO a) -> IO (Either SpawnError a)
withPty s sz f = bracket (spawn s sz) (traverse_ close) (traverse f)

-- | Close the master and the side channel, and wait for the child to exit.
-- Closing the master hangs the terminal up, which sends @SIGHUP@ to the
-- child and its foreground process group; a child still running a second
-- later is killed. A 'readSome' waiting then returns 'Nothing', and a write
-- waiting throws @EBADF@, as every use after does. Closing twice closes
-- once: a second 'close' waits for the child's exit. An exception that cuts
-- the first short kills the child at once, so it never outlives its 'Pty'.
close :: Pty -> IO ProcessStatus
close p = mask $ \restore -> do
  isFirst <- atomically $ do
    c <- readTVar p.fds.closing
    writeTVar p.fds.closing True
    pure (not c)
  if not isFirst
    then restore (awaitExit p)
    else do
      -- Uninterruptible: the uses under way end within a system call each,
      -- and an exception here would leave the descriptors open for good.
      uninterruptibleMask_ $ do
        atomically $ readTVar p.fds.users >>= \n -> when (n > 0) retry
        closeFdWith closeFd p.master
        for_ p.side $ \(Channel _ lock) -> closeSide lock
      -- No later close would kill the child, so an exception here does.
      done <- restore (timeout hangupGrace (awaitExit p)) `onException` killChild
      case done of
        Just st -> pure st
        Nothing -> killChild >> restore (awaitExit p)
  where
    -- Through the pidfd: once reaped, the child's pid may be another's.
    -- Under its lock, so the reaper cannot close it first. Uninterruptible:
    -- the lock is only ever held for one system call.
    killChild = uninterruptibleMask_ . withMVar p.pidfd $ traverse_ (`Ffi.kill` sigKILL)

-- | How long 'close' waits for a hung-up child before killing it, in
-- microseconds.
hangupGrace :: Int
hangupGrace = 1_000_000

-- | The child's process id.
processId :: Pty -> ProcessID
processId p = p.pid

-- | Wait for the child to exit, and its status. Throws what @waitpid@
-- threw, which it does only when something else reaped the child.
awaitExit :: Pty -> IO ProcessStatus
awaitExit p = readMVar p.exit >>= either throwIO pure

-- | The child's status if it has exited, without waiting.
exitStatus :: Pty -> IO (Maybe ProcessStatus)
exitStatus p = tryReadMVar p.exit >>= traverse (either throwIO pure)

-- | Wait for a child, on a thread of its own: its pidfd turns readable when
-- it exits, which the IO manager waits for, and then @waitpid@ reaps it
-- without blocking. The pidfd is closed after, under its lock.
reap :: ProcessID -> Fd -> MVar (Maybe Fd) -> IO (Either IOException ProcessStatus)
reap pid fd lock = try loop `finally` modifyMVar_ lock (\m -> Nothing <$ traverse_ closeFd m)
  where
    loop = threadWaitRead fd >> getProcessStatus False False pid >>= maybe loop pure

-- | The next bytes the child wrote, waiting for some; 'Nothing' once the
-- terminal is hung up (every process that held the slave closed it), or
-- once 'close' has begun.
readSome :: Pty -> IO (Maybe ByteString)
readSome p = join <$> using p.fds loop
  where
    -- The read first, and a wait only when there is nothing to read. The
    -- shim returns the errno, so an EAGAIN builds no exception.
    loop =
      withMVar p.buffer (`Ffi.readInto` p.master) >>= \case
        Right bs -> pure (guarded (not . BS.null) bs)
        Left e
          | e == eIO -> pure Nothing
          | e == eAGAIN ->
              ready p.fds retry threadWaitReadSTM p.master >>= \case
                Ready -> loop
                _ -> pure Nothing
          | otherwise -> throwIO (errnoToIOError "Canopy.Child.Pty.readSome" e Nothing Nothing)

-- | How much 'readSome' reads at once: the line discipline's buffer.
readSize :: (Num a) => a
readSize = 4096

-- | Write all the bytes to the terminal, as the child's keyboard, waiting
-- while its buffer is full without blocking the capability. Throws
-- @EBADF@ once 'close' has begun.
writeAll :: Pty -> ByteString -> IO ()
writeAll p = writeUntil p retry

-- | 'writeAll', cut short once the transaction succeeds, which it may while
-- the write waits or between its parts: the rest is then not written, and
-- what was is the child's to read. It is run many times, so it only looks.
writeUntil :: Pty -> STM () -> ByteString -> IO ()
writeUntil p stop bytes = do
  n <- writeFd "writeUntil" p.fds p.master stop bytes
  modifyIORef' p.paste (\o -> afterWrite o bytes n)

-- | Interrupt the child, as Ctrl-C does (§6.2). Where the terminal makes a
-- signal of its interrupt character, the input the child has not read is
-- discarded and its foreground process group sent @SIGINT@, at once: the
-- character itself would wait behind that input. Otherwise the child reads
-- keys itself (a line editor), and is sent the byte Ctrl-C types, cut short
-- as 'writeUntil' is. If the writes before it left a bracketed paste open,
-- the paste is closed first, or the byte would be more of its text; it is
-- closed after a signal too, if the terminal kept the input (@NOFLSH@).
-- Throws @EBADF@ once 'close' has begun.
sendInterrupt :: Pty -> STM () -> IO ()
sendInterrupt p stop =
  usingOpen "sendInterrupt" p.fds (Ffi.interrupt p.master) >>= \case
    -- What closes a paste may be among the input discarded, and the signal
    -- ends the child's reading of it.
    Right Ffi.Discarded -> writeIORef p.paste noPaste
    -- The child has the cut paste still to read.
    Right Ffi.Kept -> closePasteThen ""
    Right Ffi.NoSignal -> closePasteThen "\x03"
    Left e -> throwIO (errnoToIOError "Canopy.Child.Pty.sendInterrupt" e Nothing Nothing)
  where
    closePasteThen key = do
      owed <- (.owed) <$> readIORef p.paste
      n <- writeFd "sendInterrupt" p.fds p.master stop (owed <> key)
      writeIORef p.paste noPaste {owed = BS.drop n owed}

-- | Write all the bytes to the terminal, their text unechoed and the ends of
-- their lines echoed (§7.4), so that a cooked child's output starts on a row of
-- its own. A line at a time: @ECHO@ is cleared while the line discipline takes
-- a line's text, and set again before its end is written, so the child reads
-- nothing while it is off. The next waits until the child has read that line,
-- as nothing says before then what the line discipline has taken. @ECHO@ stays
-- as it is if the child changes its settings within those few microseconds (a
-- password prompt, or a line editor going raw). Where the terminal echoes no
-- lines, they are only written.
-- Cut short as 'writeUntil' is, with the settings as they were.
-- Throws @EBADF@ once 'close' has begun.
writeUnechoed :: Pty -> STM () -> ByteString -> IO ()
writeUnechoed p stop bytes = usingOpen "writeUnechoed" p.fds (go firstWait bytes)
  where
    go delay bs = unless (BS.null bs) $ do
      before <- getTerminalAttributes p.master
      let (text, rest) = BS.break (`BS.elem` "\r\n") bs
          line = text <> BS.take 1 rest
      -- Said before the settings change, and unsaid once they are back.
      r <- bracket_ (say (Just before)) (say Nothing) (Ffi.writeUnechoed p.master line)
      case r of
        Right 0 -> writeUntil p stop line >> goOn (BS.drop (BS.length line) bs)
        Right n -> modifyIORef' p.paste (\o -> afterWrite o line n) >> goOn (BS.drop n bs)
        Left e
          | e == eAGAIN -> pause p.fds stop delay >>= bool pass (go (min 32_000 (delay * 2)) bs)
          | otherwise -> throwIO (errnoToIOError "Canopy.Child.Pty.writeUnechoed" e Nothing Nothing)
    goOn bs = holds stop >>= bool (go firstWait bs) pass
    say b = atomicModifyIORef' p.unechoed (\(Unechoed n _) -> (Unechoed (n + 1) b, ()))
    firstWait = 500

-- | Wait for so many microseconds while 'using' the descriptors: whether that
-- was all of them, and neither 'close' nor the transaction came first. The
-- first throws @EBADF@.
pause :: Guard -> STM () -> Int -> IO Bool
pause g stop us = do
  over <- registerDelay us
  waitFor g stop (readTVar over >>= \o -> unless o retry) >>= \case
    Closing -> throwIO (closed "writeUnechoed")
    Stopped -> pure False
    Ready -> pure True

-- | The settings now, with the echo as it was before an unechoed write,
-- unless they are not as the write makes them: the child's own.
echoingAgain :: TerminalAttributes -> TerminalAttributes -> TerminalAttributes
echoingAgain before now
  | terminalMode EnableEcho before && all (\m -> terminalMode m now == terminalMode m unechoed) watched = now `withMode` EnableEcho
  | otherwise = now
  where
    unechoed = before `withoutMode` EnableEcho
    -- What a child that takes its terminal over changes. The same settings as
    -- canopy_pty_write_unechoed's in canopy_pty.c, which must agree: if not,
    -- 'termios' may say that the echo is off, as for a password.
    watched = [ProcessInput, KeyboardInterrupts, EnableEcho, EchoLF]

-- | Set the terminal's size. The kernel sends @SIGWINCH@ to the child's
-- foreground process group. Throws @EBADF@ once 'close' has begun.
resize :: Pty -> Size -> IO ()
resize p sz =
  usingOpen "resize" p.fds (Ffi.setSize p.master (winsize sz))
    >>= traverse_ (\e -> throwIO (errnoToIOError "Canopy.Child.Pty.resize" e Nothing Nothing))

-- | The child's terminal settings, read from the master (@tcgetattr@; on
-- Linux a master reports its slave's), so a change the child made is seen
-- at the next read, with no packet mode (§6.2). While a 'writeUnechoed' is
-- under way, the echo is the child's, not the write's. Throws @EBADF@ once
-- 'close' has begun.
termios :: Pty -> IO Termios
termios p = do
  a <- usingOpen "termios" p.fds settled
  pure
    Termios
      { canonical = terminalMode ProcessInput a,
        echo = terminalMode EnableEcho a,
        echoNewline = terminalMode EchoLF a,
        signals = terminalMode KeyboardInterrupts a,
        interrupt = byte <$> controlChar a Interrupt,
        endOfFile = byte <$> controlChar a EndOfFile
      }
  where
    byte = fromIntegral . ord
    settled = do
      Unechoed n before <- readIORef p.unechoed
      now <- getTerminalAttributes p.master
      Unechoed n' _ <- readIORef p.unechoed
      if n /= n'
        then settled
        else
          pure $! maybe now (`echoingAgain` now) before

-- | The terminal's foreground process group, read from the master
-- (@tcgetpgrp@; on Linux a master reports its slave's), if it has one: a
-- shell gives each command it runs a group of its own, and takes the terminal
-- back for its line editor (§6.4). Throws @EBADF@ once 'close' has begun.
foreground :: Pty -> IO (Maybe ProcessGroupID)
foreground p = do
  g <- usingOpen "foreground" p.fds (getTerminalProcessGroupID p.master)
  pure (g <$ guard (g > 0))

-- | The child's side channel, if it was started with one.
channel :: Pty -> Maybe Channel
channel p = p.side

-- | Write all the bytes to the side channel, waiting while the pipe is
-- full. Throws @EPIPE@ once the child has closed its end, and @EBADF@ once
-- 'closeChannel' or its 'Pty''s 'close' has begun.
writeChannel :: Channel -> ByteString -> IO ()
writeChannel (Channel g lock) bytes =
  withMVar lock $ maybe (throwIO (closed "writeChannel")) (\fd -> void (writeFd "writeChannel" g fd retry bytes))

-- | Close the side channel, once the writes under way have ended: the child
-- reads what was written and then the end of a file. Nothing is done if it is
-- closed already.
closeChannel :: Channel -> IO ()
closeChannel (Channel g lock) = void (using g (closeSide lock))

-- | Close the descriptor, if it is open.
closeSide :: MVar (Maybe Fd) -> IO ()
closeSide lock = modifyMVar_ lock (\fd -> Nothing <$ traverse_ (closeFdWith closeFd) fd)

-- | Write all of the bytes to a nonblocking descriptor under the guard, as
-- the function named, or those written before the transaction succeeded:
-- how many were.
writeFd :: String -> Guard -> Fd -> STM () -> ByteString -> IO Int
writeFd name g fd stop bytes = (\left -> BS.length bytes - left) <$> usingOpen name g (loop bytes)
  where
    -- How many bytes are left. The write first, and a wait only when the
    -- buffer is full.
    loop bs =
      if BS.null bs
        then pure 0
        else do
          r <- try @IOException (fdWrite fd bs)
          case r of
            Right n -> do
              let rest = BS.drop (fromIntegral n) bs
              if BS.null rest
                then pure 0
                else holds stop >>= bool (loop rest) (pure (BS.length rest))
            Left e
              | errnoIs eAGAIN e ->
                  ready g stop threadWaitWriteSTM fd >>= \case
                    Ready -> loop bs
                    Stopped -> pure (BS.length bs)
                    Closing -> throwIO (closed name)
              | errnoIs eINTR e -> loop bs
              | otherwise -> throwIO e

-- | Whether the exception is the errno's.
errnoIs :: Errno -> IOException -> Bool
errnoIs e ex = ex.ioe_errno == Just (code e)

code :: Errno -> CInt
code (Errno c) = c

-- | strerror, as GHC's IO errors give it.
describe :: Errno -> Text
describe e = toText (ioe_description (errnoToIOError "" e Nothing Nothing))

-- | A size as the kernel's @winsize@ holds it: rows, columns, pixel width
-- and height, each clamped to 16 bits.
winsize :: Size -> (Word16, Word16, Word16, Word16)
winsize sz = (w16 sz.rows, w16 sz.columns, w16 sz.width, w16 sz.height)
  where
    w16 = fromIntegral . clamp (0, 0xFFFF)
