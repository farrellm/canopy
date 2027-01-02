-- | The built-in profiles against the REPLs they are for (DESIGN.md §7.2):
-- python's bootstrap by the bytes it writes, and a short session of each
-- through the @canopy@ executable. Python 3 and ghci are both needed to build
-- and check this repository, so they are there; what depends on a pinned
-- version is for @canopy-e2e@ (§11.5).
module Test.Canopy.Profile.Repls (tests) where

import Canopy.Child (channelFrame)
import Canopy.Child.Model (Launch (..))
import Canopy.Child.Pty (Pty, channel, closeChannel, sendInterrupt, writeAll, writeChannel)
import Canopy.Profile (Profile (..))
import Canopy.Profile.Builtin (python)
import Control.Concurrent (threadDelay)
import Control.Concurrent.STM (retry)
import Control.Exception (finally)
import Data.ByteString qualified as BS
import System.Directory (createDirectory, getPermissions, getTemporaryDirectory, removeDirectoryRecursive, removeFile, setOwnerExecutable, setPermissions)
import System.IO (hClose, openTempFile)
import Test.Canopy.App.Session (exitsShowing, exitsWith, waitFor, withCanopy)
import Test.Canopy.App.Support (ended, outputStart)
import Test.Canopy.Child.Pty (child, inherited, readUntil, withSpawn)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertFailure, testCase, (@?=))

tests :: TestTree
tests =
  testGroup
    "Canopy.Profile.Builtin"
    [ testCase "python: an input's last value is shown, and its status marked" $
        withPython ["-q"] $ \p -> do
          submits p "1 + 1" ("2\r\n" <> done 0)
          submits p "a = 1\na\na + 1" ("2\r\n" <> done 0)
          submits p "" (done 0)
          submits p "if a:\n  print('yes')" ("yes\r\n" <> done 0),
      testCase "python: a failure is the input's own, and what follows it is not run" $
        withPython ["-q"] $ \p -> do
          raised <- submitted p "1 / 0\nprint('after')"
          assertBool "the traceback starts at the input" ("Traceback (most recent call last):\r\n  File \"<python-input-0>\", line 1" `BS.isInfixOf` raised)
          assertBool (show raised) (done 1 `BS.isSuffixOf` raised && not ("after\r\n" `BS.isInfixOf` raised))
          invalid <- submitted p "print('before')\nx y"
          assertBool (show invalid) (done 2 `BS.isSuffixOf` invalid && not ("before\r\n" `BS.isInfixOf` invalid))
          submits p "import sys; type(sys.last_value).__name__" ("'SyntaxError'\r\n" <> done 0),
      testCase "python: an unfinished input gets a prompt for more, and a blank line ends it" $
        withPython ["-q"] $ \p -> do
          asksMore p "for i in range(2):"
          asksMore p "  print(i)"
          submits p "" ("0\r\n1\r\n" <> done 0)
          asksMore p "print("
          submits p "3)" ("3\r\n" <> done 0),
      testCase "python: the terminal is the running program's, and what it left is discarded" $
        withPython ["-q"] $ \p -> do
          frame p "input('Name? ')"
          _ <- readUntil p "Name? "
          writeAll p "bob\rleft over\r"
          shown <- upToPrompt p
          assertBool (show shown) (("'bob'\r\n" <> done 0) `BS.isSuffixOf` shown)
          submits p "import select, sys; select.select([0], [], [], 0)[0]" ("[]\r\n" <> done 0),
      testCase "python: an interrupt ends what runs, or an unfinished input, and not the REPL" $
        withPython ["-q"] $ \p -> do
          frame p "print('up'); import time; time.sleep(20)"
          _ <- readUntil p "up\r\n"
          sendInterrupt p retry
          shown <- upToPrompt p
          assertBool (show shown) ("KeyboardInterrupt" `BS.isInfixOf` shown && done 1 `BS.isSuffixOf` shown)
          asksMore p "if 1:"
          sendInterrupt p retry
          _ <- upToPrompt p
          submits p "4" ("4\r\n" <> done 0),
      testCase "python: an interrupt while a large input is read does not lose the next one" $
        withPython ["-q"] $ \p -> do
          frame p ("'" <> BS.replicate 3_000_000 0x78 <> "'; None")
          sendInterrupt p retry
          _ <- upToPrompt p
          submits p "5" ("5\r\n" <> done 0),
      testCase "regression 189: python: an input too deep to compile is an error, and not the REPL's end" $
        withPython ["-q"] $ \p -> do
          shown <- submitted p (BS.intercalate "+" (replicate 200_000 "1"))
          assertBool (show (BS.takeEnd 200 shown)) (done 2 `BS.isSuffixOf` shown)
          submits p "6" ("6\r\n" <> done 0),
      testCase "regression 190: python: an interrupt ends a wait for threads at the exit" $
        withPython ["-q"] $ \p -> do
          submits p "import threading, time; threading.Thread(target=time.sleep, args=(1000,)).start()" (done 0)
          frame p "import atexit, sys; threading._register_atexit(lambda: print('exiting', flush=True)); sys.exit(7)"
          _ <- readUntil p "exiting\r\n"
          -- A signal just before python blocks would wait for the next one.
          threadDelay 200_000
          sendInterrupt p retry
          exitsWith p 7,
      testCase "regression 194: python: what a signal's handler raises at the prompt does not end the REPL" $
        withPython ["-q"] $ \p -> do
          submits p "import signal\ndef late(*_): raise TimeoutError('late')\nsignal.signal(signal.SIGALRM, late); _ = signal.setitimer(signal.ITIMER_REAL, 0.3)" (done 0)
          shown <- upToPrompt p
          assertBool (show shown) ("TimeoutError: late\r\n" `BS.isSuffixOf` shown)
          submits p "7" ("7\r\n" <> done 0),
      testCase "regression 195: python: a startup file has its own name while it runs" $
        withScript "here = __file__\n" $ \path -> do
          let name = encodeUtf8 (toText path)
          withPythonIn [("PYTHONSTARTUP", name)] ["-q"] $ \p ->
            submits p "here, '__file__' in dir()" ("('" <> name <> "', False)\r\n" <> done 0),
      testCase "regression 199: python: PYTHONINSPECT does not start another REPL at the end" $
        withPythonIn [("PYTHONINSPECT", "1")] ["-q"] $ \p -> do
          traverse_ closeChannel (channel p)
          exitsWith p 0,
      testCase "python: its names, its exit status and the end of its inputs" $ do
        withPython ["-q"] $ \p -> do
          submits p "'canopy' in dir(), __name__" ("(False, '__main__')\r\n" <> done 0)
          frame p "raise SystemExit(7)"
          exitsWith p 7
        withPython ["-q"] $ \p -> do
          traverse_ closeChannel (channel p)
          exitsWith p 0,
      testCase "python: a script is run first, with -i" $
        withScript "import sys\nx = sys.argv[1:]\n1 / 0\n" $ \path ->
          withPython ["-i", encodeUtf8 (toText path), "-q"] $ \p ->
            submits p "x" ("['-q']\r\n" <> done 0),
      testCase "a session of python through canopy" $
        withCanopy [] ["python3", "-q"] $ \p -> do
          waitFor p "> "
          writeAll p "print(6 * 7)\r"
          waitFor p "42"
          writeAll p "exit(len(input('Name? ')) + 4)\r"
          waitFor p "input> "
          writeAll p "bob\r"
          exitsWith p 7,
      testCase "regression 201: what python asks at its exit is answered through canopy" $
        withCanopy [] ["python3", "-q"] $ \p -> do
          waitFor p "> "
          writeAll p "import atexit; _ = atexit.register(lambda: print('got', input('save? ') * 2)); print('set', 'up')\r"
          waitFor p "set up"
          -- At the next prompt, or after what runs.
          writeAll p "\EOT"
          waitFor p "save?"
          waitFor p "input> "
          writeAll p "yes\r"
          shown <- exitsShowing p 0
          assertBool (show shown) ("got yesyes" `BS.isInfixOf` shown),
      testCase "python: the end of its inputs ends the prompt's row, and marks what comes after as output" $
        withPython ["-q"] $ \p -> do
          submits p "import atexit; _ = atexit.register(lambda: print('bye'))" (done 0)
          traverse_ closeChannel (channel p)
          shown <- readUntil p "bye\r\n"
          shown @?= "\r\n" <> outputStart <> "bye\r\n",
      testCase "regression 200: what stack asks before ghci starts is answered through canopy" $ do
        home <- inherited "HOME"
        withStack "printf 'Specify main module to use: '; read -r answer; echo \"main $answer\"; exec ghci -ignore-dot-ghci" $ \stack ->
          withCanopy home [stack, "ghci"] $ \p -> do
            waitFor p "input> "
            writeAll p "1\r"
            waitFor p "main 1"
            waitFor p "GHCi, version"
            writeAll p "6 * 7\r"
            waitFor p "42"
            writeAll p "\EOT"
            exitsWith p 0,
      testCase "a session of ghci through canopy" $ do
        home <- inherited "HOME"
        withCanopy home ["ghci", "-ignore-dot-ghci"] $ \p -> do
          waitFor p "GHCi, version"
          -- Typed ahead of the setup, or after it.
          writeAll p "6 * 7\r"
          waitFor p "42"
          writeAll p "\ESC[200~let a = 100\n    b =\t11\ESC[201~\r"
          writeAll p "a + b\r"
          waitFor p "111"
          writeAll p ":set prompt \"x\"\r"
          waitFor p "not sent"
          writeAll p "\EOT"
          shown <- exitsShowing p 0
          assertBool "the setup is not shown" (not ("prompt-cont" `BS.isInfixOf` shown))
    ]

-- | Run the test with the python profile's child at its first prompt.
withPython :: [ByteString] -> (Pty -> Assertion) -> Assertion
withPython = withPythonIn []

-- | The same, with these in its environment too.
withPythonIn :: [(ByteString, ByteString)] -> [ByteString] -> (Pty -> Assertion) -> Assertion
withPythonIn env args f = do
  l <- maybe (assertFailure "not a REPL's") pure (python.launch (child "python3" args) {environment = [("TERM", "dumb"), ("NO_COLOR", "1")] <> env})
  withSpawn l (\p -> upToPrompt p >> f p)

-- | Write a submission to the child.
frame :: Pty -> ByteString -> Assertion
frame p bs = maybe (assertFailure "no channel") (`writeChannel` channelFrame bs) (channel p)

-- | What the child writes up to its next primary prompt, which is not in it.
upToPrompt :: Pty -> IO ByteString
upToPrompt p = fst . BS.breakSubstring primary <$> readUntil p (primary <> ">>> \ESC]133;B\a")
  where
    primary = "\ESC]133;A\a"

-- | What the child writes for a submission, from its output's start.
submitted :: Pty -> ByteString -> IO ByteString
submitted p bs = frame p bs >> snd . BS.breakSubstring outputStart <$> upToPrompt p

-- | A submission's output and the mark of its end are these.
submits :: Pty -> ByteString -> ByteString -> Assertion
submits p bs expected = submitted p bs >>= (@?= outputStart <> expected)

-- | The child answers a submission with a prompt for more of it.
asksMore :: Pty -> ByteString -> Assertion
asksMore p bs = do
  frame p bs
  shown <- readUntil p "\ESC]133;B\a"
  shown @?= "\r\n\ESC]133;A;k=s\a... \ESC]133;B\a"

-- | The mark of an output's end, with this status.
done :: Int -> ByteString
done n = ended (show n)

-- | Run the test with a file that holds this.
withScript :: ByteString -> (FilePath -> Assertion) -> Assertion
withScript text f = do
  dir <- getTemporaryDirectory
  (path, h) <- openTempFile dir "canopy-test.py"
  (BS.hPut h text >> hClose h >> f path) `finally` removeFile path

-- | Run the test with a program called @stack@ that is this shell script.
withStack :: ByteString -> (ByteString -> Assertion) -> Assertion
withStack text f = withScript "" $ \path -> do
  let dir = path <> ".d"
      stack = dir <> "/stack"
  createDirectory dir
  (`finally` removeDirectoryRecursive dir) $ do
    BS.writeFile stack ("#!/bin/sh\n" <> text <> "\n")
    getPermissions stack >>= setPermissions stack . setOwnerExecutable True
    f (encodeUtf8 (toText stack))
