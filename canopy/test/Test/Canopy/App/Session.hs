-- | The @canopy@ executable itself on a pseudo-terminal, which is its host
-- (DESIGN.md §1.4, §5.7): what only the real feeders, signals and command
-- line show. A child's exit status, which canopy exits with, says what the
-- child was given.
module Test.Canopy.App.Session (tests) where

import Canopy.Child.Model (Launch (..))
import Canopy.Child.Pty (Pty, awaitExit, processId, readSome, withPty, writeAll)
import Data.ByteString qualified as BS
import System.Exit (ExitCode (..))
import System.Posix.Process (ProcessStatus (..))
import System.Posix.Signals (sigCONT, signalProcess)
import System.Timeout (timeout)
import Test.Canopy.Child.Pty (child, size, withTestPath)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertFailure, testCase, (@?=))

tests :: TestTree
tests =
  testGroup
    "Canopy.App.Run on a terminal"
    [ testCase "regression 108: more keys in one read than the queue holds" $
        withCanopy [] ["canopy-fake-repl"] $ \p -> do
          readUntil p "> "
          writeAll p manyKeys
          exitsWith p 7,
      testCase "regression 108: more keys typed ahead of the probe than the queue holds" $
        withCanopy [] ["canopy-fake-repl"] $ \p -> do
          -- The probe's DA1, the last of its queries: the terminal is raw.
          readUntil p "\ESC[c"
          writeAll p manyKeys
          exitsWith p 7,
      testCase "regression 109: the live region is drawn again after a stop" $
        withCanopy [] ["canopy-fake-repl"] $ \p -> do
          readUntil p "> "
          writeAll p "abc"
          readUntil p "abc"
          signalProcess sigCONT (processId p)
          readUntil p "abc",
      testCase "regression 114: a submitted input is drawn once" $
        withCanopy [] ["canopy-fake-repl"] $ \p -> do
          readUntil p "> "
          writeAll p "\ESC[200~first\nexit 7\ESC[201~"
          readUntil p "exit 7"
          writeAll p "\r"
          shown <- exitsShowing p 7
          length (filter ("exit 7" `BS.isPrefixOf`) (BS.tails shown)) @?= 1,
      -- The script counts bytes: a character lost is U+FFFD, three of them.
      testCase "regression 112: arguments and environment are UTF-8 in the C locale" $
        withCanopy [("LC_ALL", "C"), ("V", "\252")] ["sh", "-c", "exit $((${#1} * 10 + ${#V}))", "sh", "\233"] $
          \p -> exitsWith p 22,
      testCase "regression 113: the runtime's options are the child's" $
        withCanopy [("GHCRTS", "-M4g")] ["sh", "-c", "exit $#", "sh", "+RTS", "-M4g", "-RTS"] $
          \p -> exitsWith p 3
    ]
  where
    -- An input of 2007 keys that ends the fake REPL with status 7.
    manyKeys = "exit 7" <> BS.replicate 2000 0x20 <> "\r"

-- | Run the test with canopy on a terminal, with this on top of the test's
-- @PATH@ and library path (libghostty-vt's) as its environment, and these
-- arguments.
withCanopy :: [(Text, Text)] -> [Text] -> (Pty -> Assertion) -> Assertion
withCanopy env args f = do
  libs <- maybe [] (\v -> [("LD_LIBRARY_PATH", toText v)]) <$> lookupEnv "LD_LIBRARY_PATH"
  l <- withTestPath (child "canopy" args) {environment = libs <> env}
  withPty l size f >>= either (assertFailure . show) pure

-- | Read what canopy writes until the bytes appear in it, within ten seconds.
readUntil :: Pty -> ByteString -> Assertion
readUntil p needle = within ("waiting for " <> show needle) (go "")
  where
    go acc
      | needle `BS.isInfixOf` acc = pass
      | otherwise = readSome p >>= maybe (assertFailure ("hung up before " <> show needle <> ": " <> show acc)) (go . (acc <>))

-- | Read what canopy writes until it exits, within ten seconds, with this
-- status.
exitsWith :: Pty -> Int -> Assertion
exitsWith p n = void (exitsShowing p n)

-- | 'exitsWith', and what canopy wrote until then.
exitsShowing :: Pty -> Int -> IO ByteString
exitsShowing p n = within "waiting for its exit" $ do
  shown <- drain ""
  st <- awaitExit p
  st @?= Exited (ExitFailure n)
  pure shown
  where
    drain acc = readSome p >>= maybe (pure acc) (drain . (acc <>))

within :: String -> IO a -> IO a
within what = timeout 10_000_000 >=> maybe (assertFailure ("timed out " <> what)) pure
