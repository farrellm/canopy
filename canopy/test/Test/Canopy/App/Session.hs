-- | The @canopy@ executable itself on a pseudo-terminal, which is its host
-- (DESIGN.md §1.4, §5.7): what only the real feeders, signals and command
-- line show. A child's exit status, which canopy exits with, says what the
-- child was given.
module Test.Canopy.App.Session
  ( tests,

    -- * For the suite of real REPLs
    withCanopy,
    waitFor,
    exitsWith,
    exitsShowing,
  )
where

import Canopy.Child.Model (Launch (..))
import Canopy.Child.Pty (Pty, awaitExit, processId, resize, withPty, writeAll)
import Data.ByteString qualified as BS
import System.Exit (ExitCode (..))
import System.Posix.Process (ProcessStatus (..))
import System.Posix.Signals (sigCONT, signalProcess, signalProcessGroup)
import Tendril.Term.Input (Size (..))
import Test.Canopy.Child.Pty (child, inherited, readAll, readUntil, size, withTestPath, within)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertFailure, testCase, (@?=))

tests :: TestTree
tests =
  testGroup
    "Canopy.App.Run on a terminal"
    [ testCase "regression 108: more keys in one read than the queue holds" $
        withCanopy [] ["canopy-fake-repl"] $ \p -> do
          waitFor p "> "
          writeAll p manyKeys
          exitsWith p 7,
      testCase "regression 108: more keys typed ahead of the probe than the queue holds" $
        withCanopy [] ["canopy-fake-repl"] $ \p -> do
          -- The probe's DA1, the last of its queries: the terminal is raw.
          waitFor p "\ESC[c"
          writeAll p manyKeys
          exitsWith p 7,
      testCase "regression 109: the live region is drawn again after a stop" $
        withCanopy [] ["canopy-fake-repl"] $ \p -> do
          waitFor p "> "
          writeAll p "abc"
          waitFor p "abc"
          signalProcess sigCONT (processId p)
          waitFor p "abc",
      testCase "regression 117: the live region is drawn again after a stop when the output is a pipe" $ do
        l <- hostLaunch [] (child "sh" ["-c", "canopy canopy-fake-repl | cat"])
        withHost l $ \p -> do
          waitFor p "> "
          writeAll p "abc"
          waitFor p "abc"
          -- The shell, canopy and cat are one group, which the shell leads.
          signalProcessGroup sigCONT (processId p)
          waitFor p "abc",
      testCase "a host resize reaches the child's terminal" $
        withCanopy [] ["sh", "-c", "until [ \"$(stty size)\" = '30 100' ]; do sleep 0.05; done; exit 7"] $ \p -> do
          -- The first frame: the handler is installed and the child asked for.
          waitFor p "\ESC]8;;"
          resize p (Size 100 30 0 0)
          exitsWith p 7,
      -- Regression 138 (DESIGN.md §5.8, D50): the report reached the child and
      -- not the screen, which wrapped the input at 80 columns.
      testCase "regression 138: a size only the host's own report says is the screen's and the child's" $ do
        l <- hostLaunch [] (child "canopy" ["sh", "-c", "until [ \"$(stty size)\" = '30 100' ]; do sleep 0.05; done; exit 7"])
        withHostOf (Size 0 0 0 0) l $ \p -> do
          waitFor p "\ESC]8;;"
          -- Wrapped at 80 columns, and whole at 100.
          let input = BS.replicate 90 0x78
          writeAll p ("\ESC[200~" <> input <> "\ESC[201~")
          waitFor p (BS.replicate 70 0x78)
          writeAll p "\ESC[48;30;100;0;0t"
          shown <- exitsShowing p 7
          input `BS.isInfixOf` shown @?= True,
      -- The script's prompt, then a question with the echo off.
      testCase "a password typed for a running program reaches it, and is not drawn" $ do
        let script = "printf '\\033]133;A\\007$ \\033]133;B\\007'; read x; printf '\\033]133;C\\007Password: '; stty -echo; read p; [ \"$x$p\" = asks3cret ] && exit 7"
        withCanopy [] ["sh", "-c", script] $ \p -> do
          waitFor p "> "
          writeAll p "ask\r"
          waitFor p "hidden> "
          writeAll p "s3cret"
          waitFor p "*"
          writeAll p "\r"
          shown <- exitsShowing p 7
          ("s3" `BS.isInfixOf` shown) @?= False,
      testCase "regression 114: a submitted input is drawn once" $
        withCanopy [] ["canopy-fake-repl"] $ \p -> do
          waitFor p "> "
          writeAll p "\ESC[200~first\nexit 7\ESC[201~"
          waitFor p "exit 7"
          writeAll p "\r"
          shown <- exitsShowing p 7
          length (filter ("exit 7" `BS.isPrefixOf`) (BS.tails shown)) @?= 1,
      -- The script counts bytes: a character lost is U+FFFD, three of them.
      testCase "regression 112: arguments and environment are UTF-8 in the C locale" $
        withCanopy [("LC_ALL", "C"), ("V", encodeUtf8 @Text "\252")] ["sh", "-c", "exit $((${#1} * 10 + ${#V}))", "sh", encodeUtf8 @Text "\233"] $
          \p -> exitsWith p 22,
      testCase "regression 118: arguments and environment that are not UTF-8 are unchanged" $
        withCanopy [("V", "\xE9")] ["sh", "-c", "e=$(printf '\\351'); [ \"$1\" = \"$e\" ] && [ \"$V\" = \"$e\" ] && exit 7", "sh", "\xE9"] $
          \p -> exitsWith p 7,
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
withCanopy :: [(ByteString, ByteString)] -> [ByteString] -> (Pty -> Assertion) -> Assertion
withCanopy env args f = hostLaunch env (child "canopy" args) >>= (`withHost` f)

-- | A program that runs canopy, with this on top of the test's @PATH@ and
-- library path as its environment.
hostLaunch :: [(ByteString, ByteString)] -> Launch -> IO Launch
hostLaunch env l = do
  libs <- inherited "LD_LIBRARY_PATH"
  withTestPath l {environment = libs <> env}

-- | Run the test with this on a terminal.
withHost :: Launch -> (Pty -> Assertion) -> Assertion
withHost = withHostOf size

-- | 'withHost', on a terminal of this size.
withHostOf :: Size -> Launch -> (Pty -> Assertion) -> Assertion
withHostOf sz l f = withPty l sz f >>= either (assertFailure . show) pure

-- | Read what canopy writes until the bytes appear in it.
waitFor :: Pty -> ByteString -> Assertion
waitFor p = void . readUntil p

-- | Read what canopy writes until it exits, with this status.
exitsWith :: Pty -> Int -> Assertion
exitsWith p n = void (exitsShowing p n)

-- | 'exitsWith', and what canopy wrote until then.
exitsShowing :: Pty -> Int -> IO ByteString
exitsShowing p n = do
  shown <- readAll p
  st <- within "waiting for its exit" (awaitExit p)
  st @?= Exited (if n == 0 then ExitSuccess else ExitFailure n)
  pure shown
