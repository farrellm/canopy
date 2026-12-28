-- | "Tendril.Term.Tty" on a pseudo-terminal the test plays the host of
-- (DESIGN.md §5.7, §5.8): raw mode entered and put back, by the body's end,
-- an exception, a stop and a fatal signal; the size; and the probe. A stop
-- and a fatal signal are sent to a forked process, which has a process group
-- of its own, so that a stop is not discarded as one to an orphaned group.
module Test.Tendril.Term.Tty (tests) where

import Control.Concurrent (threadDelay)
import Control.Exception (ErrorCall (..), throwIO, try)
import Data.ByteString qualified as BS
import System.Exit (ExitCode (..))
import System.Posix.IO (closeFd)
import System.Posix.Process
  ( ProcessStatus (..),
    createProcessGroupFor,
    createSession,
    exitImmediately,
    forkProcess,
    getProcessID,
    getProcessStatus,
  )
import System.Posix.Signals (Handler (..), installHandler, raiseSignal, sigCONT, sigHUP, sigKILL, sigTERM, sigTSTP, signalProcess)
import System.Posix.Signals.Exts (sigWINCH)
import System.Posix.Terminal (TerminalMode (..), getTerminalAttributes, terminalMode)
import System.Posix.Types (Fd (..), ProcessID)
import System.Timeout (timeout)
import Tendril.Keymap (Key (..), key)
import Tendril.Term.Caps (Caps (..), Modes (..), queries)
import Tendril.Term.Input (InputEvent (..), KeyEvent (..), Size (..), TerminalReply (..), decoder)
import Tendril.Term.Tty hiding (now)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertFailure, testCase, (@?=))
import Test.Tendril.Term.Pty (c_set_size, hostSend, tty, withPty)

tests :: TestTree
tests =
  testGroup
    "Tendril.Term.Tty"
    [ testCase "raw mode while the body runs, and put back after" $ withPty $ \master slave -> do
        before <- modesOf slave
        withRaw (tty slave) pass $ \_ -> do
          now <- modesOf slave
          now @?= [False | _ <- now]
        after <- modesOf slave
        after @?= before
        void (drain master),
      testCase "put back after an exception" $ withPty $ \_ slave -> do
        before <- modesOf slave
        r <- try @ErrorCall (withRaw (tty slave) pass (\_ -> throwIO (ErrorCall "boom") :: IO ()))
        r @?= Left (ErrorCall "boom")
        after <- modesOf slave
        after @?= before,
      testCase "the modes are turned on, replaced, and sent off on leaving" $ withPty $ \master slave -> do
        withRaw (tty slave) pass $ \r -> do
          useModes r (Modes "<a>" "</a>")
          useModes r (Modes "<b>" "</b>")
        out <- drain master
        out @?= "<a></a><b></b>" <> shown,
      testCase "a SIGCONT with no stop enters raw mode again and redraws" $ withPty $ \_ slave -> do
        redrawn <- newEmptyMVar
        withRaw (tty slave) (putMVar redrawn ()) $ \_ -> do
          raiseSignal sigCONT
          got <- timeout 2_000_000 (takeMVar redrawn)
          got @?= Just (),
      testCase "a stop puts the terminal back, and the return enters raw mode again" $ withPty $ \master slave -> do
        before <- modesOf slave
        pid <- forkProcess $ do
          closeFd master
          _ <- getProcessID >>= createProcessGroupFor
          redrawn <- newEmptyMVar
          ok <- withRaw (tty slave) (putMVar redrawn ()) $ \r -> do
            useModes r (Modes "<on>" "<off>")
            got <- timeout 5_000_000 (takeMVar redrawn)
            now <- modesOf slave
            pure (isJust got && not (or now))
          exitImmediately (if ok then ExitSuccess else ExitFailure 1)
        expect master "<on>"
        signalProcess sigTSTP pid
        st <- waitFor pid
        st @?= Just (Stopped sigTSTP)
        stopped <- modesOf slave
        stopped @?= before
        expect master ("<off>" <> shown)
        signalProcess sigCONT pid
        end <- waitFor pid
        end @?= Just (Exited ExitSuccess)
        expect master ("<on><off>" <> shown)
        after <- modesOf slave
        after @?= before,
      testCase "regression 137: a return from a stop redraws once" $ withPty $ \master slave -> do
        -- Regression 137 (DESIGN.md §5.7, D42): the stop's handler and
        -- SIGCONT's both redrew, the second over the first.
        pid <- forkProcess $ do
          closeFd master
          _ <- getProcessID >>= createProcessGroupFor
          redraws <- newIORef (0 :: Int)
          withRaw (tty slave) (atomicModifyIORef' redraws (\n -> (n + 1, ()))) $ \r -> do
            useModes r (Modes "<on>" "<off>")
            -- Long enough for the stop, and for both handlers after it.
            let settled n = do
                  threadDelay 300_000
                  now <- readIORef redraws
                  if now > 0 || n == (0 :: Int) then pass else settled (n - 1)
            settled 15
            threadDelay 300_000
          n <- readIORef redraws
          exitImmediately (if n == 1 then ExitSuccess else ExitFailure (n + 1))
        expect master "<on>"
        signalProcess sigTSTP pid
        st <- waitFor pid
        st @?= Just (Stopped sigTSTP)
        signalProcess sigCONT pid
        end <- waitFor pid
        end @?= Just (Exited ExitSuccess),
      testCase "regression 69: a stop that is discarded enters raw mode again" $ withPty $ \master slave -> do
        -- Regression 69 (DESIGN.md §5.7, D42): a stop to an orphaned
        -- process group is discarded, and the editor went on in a cooked
        -- terminal with its modes off. A session of its own makes the
        -- child's process group orphaned, so the kernel discards the stop
        -- and no SIGCONT comes.
        pid <- forkProcess $ do
          closeFd master
          _ <- createSession
          redrawn <- newEmptyMVar
          ok <- withRaw (tty slave) (putMVar redrawn ()) $ \r -> do
            useModes r (Modes "<on>" "<off>")
            suspend r
            got <- timeout 5_000_000 (takeMVar redrawn)
            now <- modesOf slave
            pure (isJust got && not (or now))
          exitImmediately (if ok then ExitSuccess else ExitFailure 1)
        end <- waitFor pid
        end @?= Just (Exited ExitSuccess)
        expect master ("<on><off>" <> shown <> "<on><off>" <> shown),
      testCase "regression 70: a fatal signal ignored before stays ignored" $ withPty $ \master slave -> do
        -- Regression 70 (DESIGN.md §5.7, D42): under nohup a SIGHUP is
        -- ignored, but withRaw caught it and then died of it.
        pid <- forkProcess $ do
          closeFd master
          _ <- getProcessID >>= createProcessGroupFor
          _ <- installHandler sigHUP Ignore Nothing
          withRaw (tty slave) pass $ \r -> do
            useModes r (Modes "<on>" "<off>")
            raiseSignal sigHUP
            threadDelay 100_000
          exitImmediately ExitSuccess
        end <- waitFor pid
        end @?= Just (Exited ExitSuccess)
        expect master ("<on><off>" <> shown),
      testCase "a fatal signal puts the terminal back, then kills" $ withPty $ \master slave -> do
        before <- modesOf slave
        pid <- forkProcess $ do
          closeFd master
          _ <- getProcessID >>= createProcessGroupFor
          withRaw (tty slave) pass $ \r -> do
            useModes r (Modes "<on>" "<off>")
            threadDelay 5_000_000
          exitImmediately (ExitFailure 1)
        expect master "<on>"
        signalProcess sigTERM pid
        end <- waitFor pid
        end @?= Just (Terminated sigTERM False)
        expect master ("<off>" <> shown)
        after <- modesOf slave
        after @?= before,
      testCase "regression 71: putting the terminal back shows the cursor" $ withPty $ \master slave -> do
        -- Regression 71 (DESIGN.md §5.7, D42): a frame hides the cursor
        -- while it draws, or for a grid with none, and the shell got the
        -- terminal back with the cursor still hidden.
        withRaw (tty slave) pass $ \r -> void (write r "\ESC[?25l")
        out <- drain master
        out @?= "\ESC[?25l" <> shown,
      testCase "nothing is written once raw mode is left" $ withPty $ \master slave -> do
        r <- withRaw (tty slave) pass pure
        _ <- drain master
        wrote <- write r "x"
        wrote @?= False
        out <- drain master
        out @?= "",
      testCase "the size" $ withPty $ \_ slave -> do
        let Fd fd = slave
        rc <- c_set_size fd 24 80 640 480
        rc @?= 0
        s <- size (tty slave)
        s @?= Just Size {columns = 80, rows = 24, width = 640, height = 480}
        none <- size Tty {input = Fd (-1), output = Fd (-1)}
        none @?= Nothing,
      testCase "a resize runs the action" $ do
        resized <- newEmptyMVar
        onResize (putMVar resized ()) $ do
          raiseSignal sigWINCH
          got <- timeout 2_000_000 (takeMVar resized)
          got @?= Just (),
      testCase "a read waits no longer than it is allowed" $ withPty $ \master slave -> do
        withRaw (tty slave) pass $ \_ -> do
          quiet <- receive (tty slave) (Just 10_000)
          quiet @?= Quiet
          hostSend master "ab"
          got <- receive (tty slave) (Just 1_000_000)
          got @?= Bytes "ab",
      testCase "the probe reads the replies, and keeps the keys typed ahead" $ withPty $ \master slave -> do
        withRaw (tty slave) pass $ \r -> do
          -- A key typed before the replies, and one after DA1's in the same
          -- read. One write, so one read: the probe stops once DA1 answers,
          -- and a key sent in a second write may come after that, which a
          -- loaded CI runner showed. Such a key is the caller's to read.
          hostSend master "x\ESC[?1u\ESC[?2026;2$y\ESC[?62cy"
          (caps, evs, _) <- probe r 1_000_000 decoder
          caps.kittyFlags @?= Just 1
          caps.primary @?= Just [62]
          [k.chord | Key k <- evs] @?= [key (Char 'x'), key (Char 'y')]
          hostSend master "z"
          later <- receive (tty slave) (Just 1_000_000)
          later @?= Bytes "z"
        sent <- drain master
        sent @?= queries <> shown,
      testCase "regression 72: the probe keeps a reply to none of its queries" $ withPty $ \master slave -> do
        -- Regression 72 (DESIGN.md §5.7, D42): a reply before DA1's to a
        -- query the caller sent before (here DA2) was dropped, so the caller
        -- waited for it for ever.
        withRaw (tty slave) pass $ \r -> do
          hostSend master "\ESC[>1;10;0c\ESC[?1u\ESC[?62c"
          (caps, evs, _) <- probe r 1_000_000 decoder
          caps.kittyFlags @?= Just 1
          [rep | Reply rep <- evs] @?= [SecondaryAttributes [1, 10, 0]]
        void (drain master),
      testCase "regression 73: a stop after withRaw leaves the handler before" $ withPty $ \master slave -> do
        -- Regression 73 (DESIGN.md §5.7, D42): a SIGTSTP as the body
        -- returned ran stop after withRaw had put the caller's handler back,
        -- and stop then installed the default action over it. Here the
        -- handler withRaw installed is taken from it and run once withRaw
        -- has returned: the caller's handler must still catch the stop.
        pid <- forkProcess $ do
          closeFd master
          _ <- getProcessID >>= createProcessGroupFor
          caught <- newEmptyMVar
          _ <- installHandler sigTSTP (Catch (putMVar caught ())) Nothing
          late <- withRaw (tty slave) pass $ \_ -> do
            h <- installHandler sigTSTP Ignore Nothing
            _ <- installHandler sigTSTP h Nothing
            pure h
          case late of
            Catch stopLate -> stopLate
            _ -> exitImmediately (ExitFailure 2)
          got <- timeout 2_000_000 (takeMVar caught)
          exitImmediately (if isJust got then ExitSuccess else ExitFailure 1)
        end <- waitFor pid
        when (end == Just (Stopped sigTSTP)) $ do
          signalProcess sigKILL pid
          void (waitFor pid)
        end @?= Just (Exited ExitSuccess),
      testCase "regression 74: a stop after withRaw leaves the handler for the next" $ withPty $ \master slave -> do
        -- Regression 74 (DESIGN.md §5.7, D42): stop put its own handler
        -- back after the stop without the lock, so a stop as the body
        -- returned could put it back over the caller's, whose next SIGTSTP
        -- then went to a stop with no terminal to put back. As in
        -- regression 73, the handler withRaw installed is run once withRaw
        -- has returned; the caller's handler must catch the next stop too.
        pid <- forkProcess $ do
          closeFd master
          _ <- getProcessID >>= createProcessGroupFor
          caught <- newEmptyMVar
          _ <- installHandler sigTSTP (Catch (putMVar caught ())) Nothing
          late <- withRaw (tty slave) pass $ \_ -> do
            h <- installHandler sigTSTP Ignore Nothing
            _ <- installHandler sigTSTP h Nothing
            pure h
          case late of
            Catch stopLate -> stopLate
            _ -> exitImmediately (ExitFailure 2)
          once <- timeout 2_000_000 (takeMVar caught)
          raiseSignal sigTSTP
          again <- timeout 2_000_000 (takeMVar caught)
          exitImmediately (if isJust once && isJust again then ExitSuccess else ExitFailure 1)
        end <- waitFor pid
        when (isNothing end || end == Just (Stopped sigTSTP)) $ do
          signalProcess sigKILL pid
          void (waitFor pid)
        end @?= Just (Exited ExitSuccess),
      testCase "regression 75: a probe once raw mode is left sends nothing" $ withPty $ \master slave -> do
        -- Regression 75 (DESIGN.md §5.7, D42): probe wrote its queries
        -- without the lock, whatever the phase, so they could land inside a
        -- handler's bytes, or reach a shell after raw mode was left.
        r <- withRaw (tty slave) pass pure
        _ <- drain master
        (caps, evs, _) <- probe r 50_000 decoder
        caps.primary @?= Nothing
        evs @?= []
        out <- drain master
        out @?= "",
      testCase "regression 76: a fatal signal kills while a write is blocked" $ withPty $ \master slave -> do
        -- Regression 76 (DESIGN.md §5.7, D42): with the host reading
        -- nothing, a frame's write blocks holding the lock, and a fatal
        -- signal waited for the lock for ever, so the program never died.
        before <- modesOf slave
        pid <- forkProcess $ do
          closeFd master
          _ <- getProcessID >>= createProcessGroupFor
          withRaw (tty slave) pass $ \r -> void (write r (BS.replicate 1_000_000 0x78))
          exitImmediately (ExitFailure 1)
        threadDelay 300_000
        signalProcess sigTERM pid
        end <- waitFor pid
        when (isNothing end) $ do
          signalProcess sigKILL pid
          void (waitFor pid)
        end @?= Just (Terminated sigTERM False)
        after <- modesOf slave
        after @?= before,
      testCase "the probe gives up at its timeout" $ withPty $ \_ slave -> do
        withRaw (tty slave) pass $ \r -> do
          (caps, evs, _) <- probe r 50_000 decoder
          caps.primary @?= Nothing
          evs @?= []
    ]

-- | What putting the terminal back sends after the modes' off: the cursor
-- shown.
shown :: ByteString
shown = "\ESC[?25h"

-- | The modes raw mode turns off, whether each is on.
modesOf :: Fd -> IO [Bool]
modesOf fd = do
  a <- getTerminalAttributes fd
  pure (map (`terminalMode` a) [EnableEcho, ProcessInput, KeyboardInterrupts, ExtendedFunctions, StartStopOutput, MapCRtoLF])

-- | What has been written to the terminal, read from the master, waiting a
-- little for more.
drain :: Fd -> IO ByteString
drain m = go ""
  where
    go acc =
      receive (tty m) (Just 100_000) >>= \case
        Bytes bs -> go (acc <> bs)
        _ -> pure acc

-- | Read exactly these bytes from the master, waiting up to five seconds.
expect :: Fd -> ByteString -> Assertion
expect m want = go ""
  where
    go acc
      | BS.length acc >= BS.length want = acc @?= want
      | otherwise =
          receive (tty m) (Just 5_000_000) >>= \case
            Bytes bs -> go (acc <> bs)
            other -> assertFailure ("expected " <> show want <> ", got " <> show acc <> " then " <> show other)

-- | A child's next status, waiting up to five seconds ('Nothing' if it
-- does not change).
waitFor :: ProcessID -> IO (Maybe ProcessStatus)
waitFor pid = go (500 :: Int)
  where
    go 0 = pure Nothing
    go n =
      getProcessStatus False True pid >>= \case
        Just st -> pure (Just st)
        Nothing -> threadDelay 10_000 >> go (n - 1)
