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
-- whose write end canopy holds with the master. Canopy never opens the
-- slave. A program using this is built @-threaded@: the child is reaped by
-- a blocking @waitpid@.
--
-- The child's termios are read from the master ('termios'), which is how
-- canopy knows whether the child runs its own line editor or reads cooked
-- lines, and whether it turned echo off (§6.4, §7.4).
--
-- This is the engine: plain 'IO', no thread of its own but the one that
-- reaps the child. "Canopy.Child" (M3.3) puts a reader and a writer thread
-- on it (D28).
module Canopy.Child.Pty
  ( -- * Starting
    Spawn (..),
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
    resize,
    Termios (..),
    termios,

    -- * The side channel
    Channel,
    channel,
    writeChannel,
  )
where

import Canopy.Ffi.Pty qualified as Ffi
import Control.Concurrent (forkIO)
import Control.Exception (bracket, throwIO, try)
import Data.ByteString qualified as BS
import Data.Ord (clamp)
import Foreign.C.Error (Errno (..), eAGAIN, eINTR, eIO, errnoToIOError)
import Foreign.C.Types (CInt)
import GHC.Conc (closeFdWith, threadWaitRead, threadWaitWrite)
import GHC.IO.Exception (IOException (..))
import System.Posix.IO (closeFd)
import System.Posix.IO.ByteString (fdRead, fdWrite)
import System.Posix.Process (ProcessStatus, getProcessStatus)
import System.Posix.Signals (sigKILL, signalProcess)
import System.Posix.Terminal
  ( ControlCharacter (..),
    TerminalMode (..),
    controlChar,
    getTerminalAttributes,
    terminalMode,
  )
import System.Posix.Types (Fd (..), ProcessID)
import System.Timeout (timeout)
import Tendril.Term.Input (Size (..))

-- | What to start, and how.
data Spawn = Spawn
  { -- | the program, searched for in canopy's @PATH@ when it has no slash
    program :: FilePath,
    -- | its arguments, after its name (which is the program)
    arguments :: [Text],
    -- | its whole environment: nothing is inherited that is not here
    environment :: [(Text, Text)],
    -- | its working directory
    directory :: FilePath,
    -- | the terminal's size
    size :: Size,
    -- | whether it gets a side channel as fd 3 (§7.5)
    sideChannel :: Bool
  }
  deriving stock (Eq, Show)

-- | Why a child could not be started: the errno of what failed, from opening
-- the terminal to the @exec@. A program that is not found and a directory
-- that does not exist are both @ENOENT@, which is why both are named.
data SpawnError = SpawnError
  { -- | the program
    program :: FilePath,
    -- | the directory it was to start in
    directory :: FilePath,
    -- | the errno
    errno :: CInt,
    -- | the errno's description (@strerror@)
    reason :: Text
  }
  deriving stock (Eq, Show)

-- | A child on a pseudo-terminal.
data Pty = Pty
  { master :: Fd,
    pid :: ProcessID,
    side :: Maybe Channel,
    -- | filled once, by the thread that reaps the child
    exit :: MVar (Either IOException ProcessStatus),
    -- | the descriptors are still open
    open :: IORef Bool
  }

-- | The write end of a child's side channel (§7.5).
newtype Channel = Channel Fd

-- | Start a child on a new pseudo-terminal of the size it names, with @IUTF8@
-- set (a cooked child's line discipline erases a whole UTF-8 character only
-- with it). A thread waits for its exit ('awaitExit'). The caller must
-- 'close' it; 'withPty' does.
spawn :: Spawn -> IO (Either SpawnError Pty)
spawn s = do
  r <-
    Ffi.spawn
      s.program
      (map encodeUtf8 (toText s.program : s.arguments))
      [encodeUtf8 (k <> "=" <> v) | (k, v) <- s.environment]
      s.directory
      (winsize s.size)
      s.sideChannel
  case r of
    Left e@(Errno c) ->
      pure . Left $
        SpawnError {program = s.program, directory = s.directory, errno = c, reason = describe e}
    Right sp -> do
      exit <- newEmptyMVar
      _ <- forkIO (reap sp.pid >>= putMVar exit)
      open <- newIORef True
      pure . Right $
        Pty {master = sp.master, pid = sp.pid, side = Channel <$> sp.channel, exit, open}

-- | Start a child, run the action with it, and 'close' it after, however
-- the action ends.
withPty :: Spawn -> (Pty -> IO a) -> IO (Either SpawnError a)
withPty s f = bracket (spawn s) (traverse_ close) (traverse f)

-- | Close the master and the side channel, and wait for the child to exit.
-- Closing the master hangs the terminal up, which sends @SIGHUP@ to the
-- child and its foreground process group; a child still running a second
-- later is killed. Closing twice closes once.
close :: Pty -> IO ProcessStatus
close p = do
  wasOpen <- atomicModifyIORef' p.open (False,)
  when wasOpen $ do
    closeFdWith closeFd p.master
    for_ p.side $ \(Channel fd) -> closeFdWith closeFd fd
  done <- timeout hangupGrace (awaitExit p)
  case done of
    Just st -> pure st
    Nothing -> do
      void (try @IOException (signalProcess sigKILL p.pid))
      awaitExit p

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

-- | Wait for a child, on a thread of its own: @waitpid@ is a safe call,
-- which blocks this thread alone.
reap :: ProcessID -> IO (Either IOException ProcessStatus)
reap pid = try loop
  where
    loop = getProcessStatus True False pid >>= maybe loop pure

-- | The next bytes the child wrote, waiting for some; 'Nothing' once the
-- terminal is hung up (every process that held the slave closed it).
readSome :: Pty -> IO (Maybe ByteString)
readSome p = loop
  where
    loop = do
      threadWaitRead p.master
      r <- try @IOException (fdRead p.master readSize)
      case r of
        Right bs
          | BS.null bs -> pure Nothing
          | otherwise -> pure (Just bs)
        Left e
          | e.ioe_errno `elem` map Just [code eAGAIN, code eINTR] -> loop
          | e.ioe_errno == Just (code eIO) -> pure Nothing
          | otherwise -> throwIO e

-- | How much 'readSome' reads at once: the line discipline's buffer.
readSize :: (Num a) => a
readSize = 4096

-- | Write all the bytes to the terminal, as the child's keyboard, waiting
-- while its buffer is full without blocking the capability.
writeAll :: Pty -> ByteString -> IO ()
writeAll p = writeFd p.master

-- | Set the terminal's size. The kernel sends @SIGWINCH@ to the child's
-- foreground process group.
resize :: Pty -> Size -> IO ()
resize p sz =
  Ffi.setSize p.master (winsize sz)
    >>= traverse_ (\e -> throwIO (errnoToIOError "Canopy.Child.Pty.resize" e Nothing Nothing))

-- | The child's terminal settings that canopy reads (§6.2, §7.4).
data Termios = Termios
  { -- | @ICANON@: the line discipline reads lines (a cooked child)
    canonical :: Bool,
    -- | @ECHO@: the line discipline echoes what it receives
    echo :: Bool,
    -- | @ECHONL@: it echoes a newline even without 'echo'
    echoNewline :: Bool,
    -- | @ISIG@: 'interrupt' sends @SIGINT@
    signals :: Bool,
    -- | @VINTR@, unless disabled
    interrupt :: Maybe Word8,
    -- | @VEOF@, unless disabled
    endOfFile :: Maybe Word8
  }
  deriving stock (Eq, Show)

-- | The child's terminal settings, read from the master (@tcgetattr@; on
-- Linux a master reports its slave's), so a change the child made is seen
-- at the next read, with no packet mode (§6.2).
termios :: Pty -> IO Termios
termios p = do
  a <- getTerminalAttributes p.master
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

-- | The child's side channel, if it was started with one.
channel :: Pty -> Maybe Channel
channel p = p.side

-- | Write all the bytes to the side channel, waiting while the pipe is
-- full. Throws @EPIPE@ once the child has closed its end.
writeChannel :: Channel -> ByteString -> IO ()
writeChannel (Channel fd) = writeFd fd

-- | Write all of the bytes to a nonblocking descriptor.
writeFd :: Fd -> ByteString -> IO ()
writeFd fd bs = unless (BS.null bs) $ do
  threadWaitWrite fd
  r <- try @IOException (fdWrite fd bs)
  case r of
    Right n -> writeFd fd (BS.drop (fromIntegral n) bs)
    Left e
      | e.ioe_errno `elem` map Just [code eAGAIN, code eINTR] -> writeFd fd bs
      | otherwise -> throwIO e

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
