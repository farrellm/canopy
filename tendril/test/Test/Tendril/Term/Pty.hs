-- | A pseudo-terminal the test plays the host of (DESIGN.md §5.7, §11.2),
-- shared by "Test.Tendril.Term.Tty" and "Test.Tendril.Run": the master is
-- the host's end, the slave the program's.
module Test.Tendril.Term.Pty
  ( withPty,
    tty,
    hostSend,
    c_set_size,
  )
where

import Control.Exception (finally)
import Data.ByteString qualified as BS
import Foreign.C.Types (CInt (..), CUShort (..))
import System.Posix.IO (closeFd)
import System.Posix.IO.ByteString (fdWrite)
import System.Posix.Terminal (openPseudoTerminal)
import System.Posix.Types (Fd)
import Tendril.Term.Tty (Tty (..))

-- | Set a terminal's rows, columns and pixel size (@TIOCSWINSZ@), which
-- tendril never does: 0 on success.
foreign import ccall unsafe "tendril_test_set_size"
  c_set_size :: CInt -> CUShort -> CUShort -> CUShort -> CUShort -> IO CInt

-- | A pseudo-terminal, master and slave, closed after, however the body
-- ends.
withPty :: (Fd -> Fd -> IO a) -> IO a
withPty f = do
  (m, s) <- openPseudoTerminal
  f m s `finally` (closeFd s >> closeFd m)

-- | Both ends of a terminal on one descriptor.
tty :: Fd -> Tty
tty fd = Tty {input = fd, output = fd}

-- | Write bytes as the host, all of them.
hostSend :: Fd -> ByteString -> IO ()
hostSend fd bs = unless (BS.null bs) $ do
  n <- fdWrite fd bs
  hostSend fd (BS.drop (fromIntegral n) bs)
