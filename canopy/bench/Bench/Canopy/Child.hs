-- | The child's reader and writer threads (PLAN.md M3.3, DESIGN.md §6.2,
-- §6.3, §12.3), on real terminals.
--
-- * @keys@: 1,000 keys sent to @cat@ one at a time, each waiting for its
--   echo: the writer, and one read and one settings read for each key, as
--   a child's echo of typing is.
-- * @termios@: 1,000 reads of the settings alone.
--
-- Each runs a whole child's life (spawn, the work, the hang-up), so the
-- life alone is @life@. CI gates these.
--
-- @Throughput@'s @output@ is a child that writes 1 MiB of lines and exits,
-- each read handed to the sink with the terminal's settings read after it,
-- until the child ends: the reader on a busy child. The kernel decides how
-- much each read gets, and a read's cost is most of what it allocates, so
-- its allocation moved by up to 10% between runs. It is reported, as time
-- is, and not gated (CI's @--only@).
module Bench.Canopy.Child (benchmarks, throughput) where

import Canopy.Child (Child, runChildPty, send, spawn)
import Canopy.Child.Model (ChildEvent (..), Launch (..))
import Canopy.Child.Pty qualified as Pty
import Control.Concurrent.STM (newTQueueIO, readTQueue, writeTQueue)
import Data.ByteString qualified as BS
import Effectful (Eff, IOE, runEff)
import Tendril.Term.Input (Size (..))
import Test.Tasty.Bench (Benchmark, bench, bgroup, whnfIO)

-- | The benchmark tree.
benchmarks :: Benchmark
benchmarks =
  bgroup
    "Child"
    [ bench "life" (whnfIO (untilEnd (sh "exit 0"))),
      bench "keys" (whnfIO keys),
      bench "termios" (whnfIO termios1000)
    ]

-- | The benchmarks whose allocation depends on the kernel's reads.
throughput :: Benchmark
throughput =
  bgroup
    "Throughput"
    [bench "output" (whnfIO (untilEnd (sh "yes 0123456789abcdefghijklmnopqrstuvwxyz0123456789abcdefghijklmnopqrstuvwxy | head -c 1048576")))]

-- | A shell running the command.
sh :: ByteString -> Launch
sh cmd = Launch {program = "/bin/sh", arguments = ["-c", cmd], environment = [("PATH", "/usr/bin:/bin")], directory = "/", sideChannel = False}

size :: Size
size = Size {columns = 80, rows = 24, width = 0, height = 0}

-- | Run the child until it ends, and count the bytes it wrote.
untilEnd :: Launch -> IO Int
untilEnd l = do
  q <- newTQueueIO
  runEff . runChildPty (atomically . writeTQueue q) $ do
    _ <- spawn l size
    liftIO (count q 0)
  where
    count q !n =
      atomically (readTQueue q) >>= \case
        Output _ bs -> count q (n + BS.length bs)
        Ended _ _ -> pure n
        _ -> count q n

-- | 1,000 keys to @cat@, each sent once the one before has been echoed.
keys :: IO Int
keys = do
  q <- newTQueueIO
  runEff . runChildPty (atomically . writeTQueue q) $ do
    r <- spawn (sh "exec cat") size
    case r of
      Left e -> error (show e)
      Right cid -> do
        let go :: Int -> Int -> Eff '[Child, IOE] Int
            go 0 !n = pure n
            go k !n = send cid "x" >> liftIO (echo q) >>= go (k - 1) . (n +)
        go 1000 0
  where
    echo q =
      atomically (readTQueue q) >>= \case
        Output _ bs -> pure (BS.length bs)
        _ -> echo q

-- | 1,000 reads of a terminal's settings.
termios1000 :: IO Int
termios1000 = do
  r <- Pty.withPty (sh "exec cat") size $ \p ->
    let go :: Int -> Int -> IO Int
        go 0 !n = pure n
        go k !n = Pty.termios p >>= \t -> go (k - 1) (if t.echo then n + 1 else n)
     in go 1000 0
  either (error . show) pure r
