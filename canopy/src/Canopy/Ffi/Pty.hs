{-# LANGUAGE CApiFFI #-}

-- | The PTY shim (@cbits/canopy_pty.c@, DESIGN.md §6.2): the one place canopy
-- marshals pointers for it (§10.6). Private to "Canopy.Child.Pty" (§2.6 rule
-- 3), which gives it its types; what this module exports takes and returns
-- plain values.
module Canopy.Ffi.Pty
  ( Spawned (..),
    spawn,
    setSize,
    kill,
    Interrupted (..),
    interrupt,
    ReadBuffer,
    newReadBuffer,
    readInto,
    writeUnechoed,
  )
where

import Data.ByteString qualified as BS
import Foreign.C.Error (Errno (..))
import Foreign.C.String (CString)
import Foreign.C.Types (CInt (..), CLong (..), CSize (..))
import Foreign.ForeignPtr (ForeignPtr, mallocForeignPtrBytes, withForeignPtr)
import Foreign.Marshal.Alloc (alloca)
import Foreign.Marshal.Array (withArray0)
import Foreign.Marshal.Utils (withMany)
import Foreign.Ptr (Ptr, castPtr, nullPtr)
import Foreign.Storable (peek)
import System.Posix.Internals (withFilePath)
import System.Posix.Types (CPid (..), Fd (..), ProcessID)

-- safe: it calls nothing back, but can run long (posix_spawnp searches PATH
-- and waits for the child's exec), and an unsafe call would hold up every
-- Haskell thread at the next GC (DESIGN.md §3.3, §5A.3). A safe call runs on
-- the calling OS thread, so the mask the spawn reads is still its own.
foreign import capi safe "canopy_pty.h canopy_pty_spawn"
  c_spawn ::
    CString ->
    Ptr CString ->
    Ptr CString ->
    CString ->
    Word16 ->
    Word16 ->
    Word16 ->
    Word16 ->
    CInt ->
    Ptr CInt ->
    Ptr CPid ->
    Ptr CInt ->
    Ptr CInt ->
    IO CInt

-- unsafe: one system call, which calls nothing back.
foreign import capi unsafe "canopy_pty.h canopy_pty_kill"
  c_kill :: CInt -> CInt -> IO CInt

-- unsafe: one ioctl, which calls nothing back.
foreign import capi unsafe "canopy_pty.h canopy_pty_set_size"
  c_set_size :: CInt -> Word16 -> Word16 -> Word16 -> Word16 -> IO CInt

-- safe: it calls nothing back and never waits for the child, but opens and
-- closes the slave, which take locks of the kernel's; and it is rare.
foreign import capi safe "canopy_pty.h canopy_pty_interrupt"
  c_interrupt :: CInt -> IO CInt

-- unsafe: one read of a nonblocking descriptor, which never waits, and
-- calls nothing back.
foreign import capi unsafe "canopy_pty.h canopy_pty_read"
  c_read :: CInt -> Ptr Word8 -> CSize -> IO CLong

-- safe: it calls nothing back and never waits for the child, but does wait for
-- the kernel's worker that hands the line discipline what was written, which
-- a busy machine can hold up.
foreign import capi safe "canopy_pty.h canopy_pty_write_unechoed"
  c_write_unechoed :: CInt -> Ptr Word8 -> CSize -> IO CLong

-- | A child started on a pseudo-terminal: the master, the child, and the
-- side channel's write end if one was asked for.
data Spawned = Spawned
  { -- | the master, @O_CLOEXEC@ and @O_NONBLOCK@
    master :: Fd,
    -- | the child, the leader of its own session
    pid :: ProcessID,
    -- | a pidfd for the child, @O_CLOEXEC@
    pidfd :: Fd,
    -- | the write end of the pipe that is the child's fd 3
    channel :: Maybe Fd
  }

-- | Open a pseudo-terminal of the given rows, columns and pixel width and
-- height, and start the program (searched for in canopy's @PATH@) on it with
-- the arguments (after its name, which is the program as given, byte for
-- byte) and the environment (each @NAME=value@), in the directory; with a
-- side channel as fd 3 when asked.
-- @SIGCHLD@ is set to its default first if canopy ignores it. The errno of
-- what failed otherwise, with nothing left open or running.
spawn ::
  FilePath ->
  [ByteString] ->
  [ByteString] ->
  FilePath ->
  (Word16, Word16, Word16, Word16) ->
  Bool ->
  IO (Either Errno Spawned)
spawn file args env dir (rows, cols, xpixel, ypixel) side =
  withFilePath file $ \cfile ->
    withFilePath dir $ \cdir ->
      withMany BS.useAsCString args $ \cargs ->
        withMany BS.useAsCString env $ \cenv ->
          withArray0 nullPtr (cfile : cargs) $ \argv ->
            withArray0 nullPtr cenv $ \envp ->
              alloca $ \pm -> alloca $ \pp -> alloca $ \pf -> alloca $ \pc -> do
                err <-
                  c_spawn cfile argv envp cdir rows cols xpixel ypixel (bool 0 1 side) pm pp pf pc
                case toErrno err of
                  Just e -> pure (Left e)
                  Nothing -> do
                    m <- peek pm
                    p <- peek pp
                    f <- peek pf
                    c <- peek pc
                    pure . Right $
                      Spawned
                        { master = Fd m,
                          pid = p,
                          pidfd = Fd f,
                          channel = if c < 0 then Nothing else Just (Fd c)
                        }

-- | Set the terminal's rows, columns and pixel width and height, through its
-- master. The errno when that fails.
setSize :: Fd -> (Word16, Word16, Word16, Word16) -> IO (Maybe Errno)
setSize (Fd fd) (rows, cols, xpixel, ypixel) = toErrno <$> c_set_size fd rows cols xpixel ypixel

-- | Send the signal to the process the pidfd names. The errno when that
-- fails: @ESRCH@ once it has been reaped, never another process's signal.
kill :: Fd -> CInt -> IO (Maybe Errno)
kill (Fd fd) sig = toErrno <$> c_kill fd sig

-- | What an 'interrupt' did.
data Interrupted
  = -- | nothing: the terminal makes no signal of its interrupt character
    NoSignal
  | -- | sent the signal, and discarded the input the child had not read
    Discarded
  | -- | sent the signal, and kept that input (@NOFLSH@, or a failed flush)
    Kept

-- | Discard the input the child has not read, unless the terminal keeps it,
-- and send @SIGINT@ to the terminal's foreground process group, through its
-- master. The errno when that fails.
interrupt :: Fd -> IO (Either Errno Interrupted)
interrupt (Fd fd) = do
  r <- c_interrupt fd
  pure $ case r of
    0 -> Right NoSignal
    1 -> Right Discarded
    _ | r < 0 -> Left (Errno (negate r))
    _ -> Right Kept

-- | Memory a read goes into before its bytes are copied out, kept for many
-- reads: a fresh buffer of the most a read may get would be a large pinned
-- allocation for each, however little it read (DESIGN.md §12.3). One
-- read at a time uses it.
data ReadBuffer = ReadBuffer Int (ForeignPtr Word8)

-- | A buffer for reads of at most the bytes given.
newReadBuffer :: Int -> IO ReadBuffer
newReadBuffer n = ReadBuffer n <$> mallocForeignPtrBytes n

-- | Read from the nonblocking descriptor through the buffer: a copy of the
-- bytes read, empty at the end, or the errno (@EAGAIN@ when there is
-- nothing yet). Never waits.
readInto :: ReadBuffer -> Fd -> IO (Either Errno ByteString)
readInto (ReadBuffer n fp) (Fd fd) = withForeignPtr fp $ \buf -> do
  r <- c_read fd buf (fromIntegral n)
  if r < 0
    then pure (Left (Errno (fromIntegral (negate r))))
    else Right <$> BS.packCStringLen (castPtr buf, fromIntegral r)

-- | Type one line, with its end if it has one, at the child whose terminal's
-- master this is, its text unechoed and its end echoed: how many of its bytes
-- were written. None, if the terminal echoes no lines, so that there is
-- nothing to keep from being echoed. The errno when that fails: @EAGAIN@ while
-- the child has an earlier line to read. Never waits for the child.
writeUnechoed :: Fd -> ByteString -> IO (Either Errno Int)
writeUnechoed (Fd fd) line = BS.useAsCStringLen line $ \(buf, n) -> do
  r <- c_write_unechoed fd (castPtr buf) (fromIntegral n)
  pure (if r < 0 then Left (Errno (fromIntegral (negate r))) else Right (fromIntegral r))

-- | The errno a shim function returned, unless it is 0.
toErrno :: CInt -> Maybe Errno
toErrno err = if err == 0 then Nothing else Just (Errno err)
