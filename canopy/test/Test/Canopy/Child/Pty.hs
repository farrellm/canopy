-- | The child's pseudo-terminal (DESIGN.md §6.2), against real children:
-- @sh@, @cat@, @stty@ and @sleep@. What the kernel holds about a child is
-- read from @/proc@, so this suite is Linux's, as the spawn is (D-deferred-5).
module Test.Canopy.Child.Pty
  ( tests,

    -- * For the other suites
    child,
    size,
    withTestPath,
    withSpawn,
    inherited,
    readUntil,
    readAll,
    within,
  )
where

import Canopy.Child.Pty
  ( Launch (..),
    Pty,
    SpawnError (..),
    Termios (..),
    awaitExit,
    channel,
    close,
    processId,
    readSome,
    resize,
    spawn,
    termios,
    withPty,
    writeAll,
    writeChannel,
  )
import Control.Concurrent (forkIO, runInBoundThread)
import Control.Exception (finally, try)
import Data.Bits (testBit)
import Data.ByteString qualified as BS
import Data.Text qualified as T
import Foreign.C.Error (Errno (..), eBADF, eNOENT)
import Foreign.C.Types (CInt)
import GHC.IO.Exception (IOException (..))
import Numeric (readHex)
import System.Directory
  ( canonicalizePath,
    createFileLink,
    findExecutable,
    getSymbolicLinkTarget,
    getTemporaryDirectory,
    listDirectory,
    removeFile,
  )
import System.Exit (ExitCode (..))
import System.IO (hClose, openTempFile)
import System.Posix.Env.ByteString (getEnv)
import System.Posix.Process (ProcessStatus (..), getProcessID)
import System.Posix.Signals
  ( Handler (..),
    Signal,
    addSignal,
    blockSignals,
    emptySignalSet,
    installHandler,
    sigCHLD,
    sigHUP,
    sigKILL,
    sigPIPE,
    sigUSR1,
    unblockSignals,
  )
import System.Timeout (timeout)
import Tendril.Term.Input (Size (..))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertFailure, testCase, (@?=))

tests :: TestTree
tests =
  testGroup
    "Canopy.Child.Pty"
    [ testCase "the child leads a new session, whose controlling terminal is the slave" $
        withChild "cat" [] $ \p -> do
          stat <- procStat p
          let pid = fromIntegral (processId p)
          stat.pgrp @?= pid
          stat.session @?= pid
          stat.foreground @?= pid
          assertBool "it has a controlling terminal" (stat.tty /= 0)
          fds <- mapM (\fd -> getSymbolicLinkTarget (proc p ("fd/" <> fd))) ["0", "1", "2"]
          assertBool ("0, 1 and 2 are one slave: " <> show fds) $
            all ("/dev/pts/" `isPrefixOf`) fds && length (ordNub fds) == 1,
      testCase "the child opens /dev/tty" $
        withChild "sh" ["-c", ": </dev/tty && echo tty-opened"] $ \p ->
          void (readUntil p "tty-opened"),
      -- Regression 90 (DESIGN.md §6.2): every child inherited a pipe GHC's
      -- runtime holds without O_CLOEXEC.
      testCase "regression 90: the child has fds 0 to 2 alone, and 3 with a side channel" $ do
        withSpawn waiting $ \p -> running p >> fdsOf p >>= (@?= ["0", "1", "2"])
        withSpawn waiting {sideChannel = True} $ \p ->
          running p >> fdsOf p >>= (@?= ["0", "1", "2", "3"]),
      testCase "the child reads what is written on the side channel from fd 3" $
        withSpawn ((child "sh" ["-c", "read line <&3; echo \"got:$line\""]) {sideChannel = True}) $ \p ->
          case channel p of
            Nothing -> assertFailure "no channel"
            Just c -> do
              writeChannel c "a frame\n"
              void (readUntil p "got:a frame"),
      testCase "without a side channel there is none" $
        withChild "cat" [] $
          \p -> isNothing (channel p) @?= True,
      testCase "the child has every signal at its default and none blocked, whatever canopy has" $
        -- Bound, so the mask is the spawning thread's. SIGPIPE stays ignored:
        -- GHC's runtime catches it with an empty handler, which a write to a
        -- closed pipe treats alike (EPIPE).
        runInBoundThread $ do
          _ <- installHandler sigPIPE Ignore Nothing
          blockSignals (addSignal sigUSR1 emptySignalSet)
          flip finally (unblockSignals (addSignal sigUSR1 emptySignalSet)) $ do
            own <- status "/proc/thread-self/status"
            assertBool "the test ignores SIGPIPE" (hasSignal sigPIPE (field "SigIgn" own))
            assertBool "the test blocks SIGUSR1" (hasSignal sigUSR1 (field "SigBlk" own))
            withChild "cat" [] $ \p -> do
              st <- status (proc p "status")
              field "SigIgn" st @?= Just 0
              field "SigBlk" st @?= Just 0,
      testCase "the child starts in the launch's directory" $ do
        dir <- canonicalizePath =<< getTemporaryDirectory
        withSpawn (childIn dir "cat" []) $ \p ->
          getSymbolicLinkTarget (proc p "cwd") >>= (@?= dir),
      testCase "the child's environment is the launch's" $
        withSpawn ((child "sh" ["-c", "echo \"x=$CANOPY_TEST_VAR\""]) {environment = [("CANOPY_TEST_VAR", "set")]}) $ \p ->
          void (readUntil p "x=set"),
      testCase "the terminal starts cooked, echoing and with IUTF8" $
        withChild "stty" ["-a"] $ \p -> do
          t <- termios p
          t
            @?= Termios
              { canonical = True,
                echo = True,
                echoNewline = False,
                signals = True,
                interrupt = Just 3,
                endOfFile = Just 4
              }
          out <- readAll p
          assertBool "iutf8" (" iutf8" `BS.isInfixOf` out && not ("-iutf8" `BS.isInfixOf` out)),
      testCase "a termios change the child makes is seen from the master" $
        withChild "sh" ["-c", "stty -echo -icanon; echo changed; exec cat"] $ \p -> do
          _ <- readUntil p "changed"
          t <- termios p
          (t.echo, t.canonical) @?= (False, False),
      testCase "the terminal has the launch's size, and a resize reaches the child" $
        withChild "sh" ["-c", "stty size; read x; stty size"] $ \p -> do
          _ <- readUntil p "24 80"
          resize p Size {columns = 100, rows = 30, width = 0, height = 0}
          writeAll p "go\r"
          void (readUntil p "30 100"),
      testCase "the child's exit status, and its output ends" $
        withChild "sh" ["-c", "echo bye; exit 3"] $ \p -> do
          out <- readAll p
          assertBool "its output" ("bye" `BS.isInfixOf` out)
          awaitExit p >>= (@?= Exited (ExitFailure 3)),
      testCase "closing hangs the child up" $ do
        p <- spawnOrFail (child "cat" [])
        st <- close p
        st @?= Terminated sigHUP False
        close p >>= (@?= st),
      testCase "closing kills a child that ignores the hangup" $ do
        p <- spawnOrFail (child "sh" ["-c", "trap '' HUP; echo ready; exec sleep 60"])
        _ <- readUntil p "ready"
        close p >>= (@?= Terminated sigKILL False),
      -- Regression 94 (DESIGN.md §6.2): the child outlived a close cut short
      -- in its grace, and a second close waited for it for good.
      testCase "regression 94: a close interrupted in its grace still kills the child" $ do
        p <- spawnOrFail (child "sh" ["-c", "trap '' HUP; echo ready; exec sleep 60"])
        _ <- readUntil p "ready"
        timeout 100_000 (close p) >>= (@?= Nothing)
        timeout 5_000_000 (close p) >>= (@?= Just (Terminated sigKILL False)),
      -- Regression 91 (DESIGN.md §6.2): with SIGCHLD ignored, as it survives
      -- exec, the kernel reaped the child, and the reaper's waitpid waited
      -- for every child and failed.
      testCase "regression 91: a child's exit is read when canopy has SIGCHLD ignored" $ do
        old <- installHandler sigCHLD Ignore Nothing
        flip finally (installHandler sigCHLD old Nothing) $ do
          r <-
            timeout 5_000_000 . withChild "sh" ["-c", "exit 4"] $
              awaitExit >=> (@?= Exited (ExitFailure 4))
          r @?= Just (),
      -- Regression 92 (DESIGN.md §6.2): a use after close reached the
      -- master's descriptor number, which the next open is given.
      testCase "regression 92: after close, nothing reaches the master's old descriptor" $ do
        p <- spawnOrFail (child "cat" []) {sideChannel = True}
        _ <- close p
        dir <- getTemporaryDirectory
        (path, h) <- openTempFile dir "canopy-test"
        flip finally (removeFile path) $ do
          wrote <- try @IOException (writeAll p "leaked")
          hClose h
          readFileBS path >>= (@?= "")
          errnoOf wrote @?= Just (errnoCode eBADF)
          readSome p >>= (@?= Nothing)
          badDescriptor (termios p)
          badDescriptor (resize p (Size {columns = 1, rows = 1, width = 0, height = 0}))
          for_ (channel p) $ \c -> badDescriptor (writeChannel c "leaked"),
      -- Regression 93 (DESIGN.md §6.2): closing woke a waiting readSome with
      -- the IO manager's exception.
      testCase "regression 93: a readSome waiting when close runs returns Nothing" $ do
        p <- spawnOrFail waiting
        running p
        result <- newEmptyMVar
        _ <- forkIO (try @IOException (readSome p) >>= putMVar result)
        _ <- close p
        timeout 5_000_000 (takeMVar result) >>= (@?= Just (Right Nothing)),
      -- Regression 95 (DESIGN.md §6.2): argv[0] went through Text, which
      -- turned the byte of a path that is not valid in canopy's locale into
      -- U+FFFD.
      testCase "regression 95: argv[0] is the program's path, byte for byte" $ do
        sh <- findExecutable "sh" >>= maybe (assertFailure "no sh") pure
        dir <- getTemporaryDirectory
        self <- getProcessID
        -- U+DCE9 is how GHC decodes the byte 0xE9 when it is not valid.
        let name = "canopy-test-" <> show self
            path = dir <> "/" <> name <> "\xDCE9"
        createFileLink sh path
        flip finally (removeFile path) $
          withSpawn (child path ["-c", "echo running; read x"]) $ \p -> do
            running p
            cmdline <- readFileBS (proc p "cmdline")
            assertBool (show cmdline) ((encodeUtf8 (toText name) <> "\xE9\0-c\0") `BS.isInfixOf` cmdline),
      testCase "a running child holds no OS thread of canopy's" $ do
        -- One first, so a worker the spawn's safe call needs is there.
        warm <- spawnOrFail waiting
        flip finally (close warm) $ do
          running warm
          before <- osThreads
          ps <- replicateM 16 (spawnOrFail waiting)
          flip finally (traverse_ close ps) $ do
            traverse_ running ps
            after <- osThreads
            assertBool ("OS threads went from " <> show before <> " to " <> show after) $
              after - before < 8,
      testCase "a program that is not found is an error" $
        notFound (child "canopy-no-such-program" []),
      testCase "a directory that does not exist is an error" $
        notFound (childIn "/canopy-no-such-directory" "cat" [])
    ]
  where
    errnoCode (Errno c) = c
    errnoOf :: Either IOException a -> Maybe CInt
    errnoOf = either (.ioe_errno) (const Nothing)
    badDescriptor :: IO a -> Assertion
    badDescriptor act = try act >>= (@?= Just (errnoCode eBADF)) . errnoOf
    notFound :: Launch -> Assertion
    notFound s = spawn s size >>= (@?= errnoCode eNOENT) . either (.errno) (const 0)

-- | A child of the program with the arguments, in canopy's environment and
-- directory, with no side channel.
child :: FilePath -> [ByteString] -> Launch
child = childIn "/"

-- | The same, in a directory.
childIn :: FilePath -> FilePath -> [ByteString] -> Launch
childIn dir prog args =
  Launch
    { program = prog,
      arguments = args,
      environment = [],
      directory = dir,
      sideChannel = False
    }

-- | Every child's terminal: 80 by 24.
size :: Size
size = Size {columns = 80, rows = 24, width = 0, height = 0}

withChild :: FilePath -> [ByteString] -> (Pty -> Assertion) -> Assertion
withChild prog args = withSpawn (child prog args)

-- | Run the test with the child, which gets @PATH@ from the test's
-- environment on top of its own.
withSpawn :: Launch -> (Pty -> Assertion) -> Assertion
withSpawn s f = do
  s' <- withTestPath s
  withPty s' size f >>= either (assertFailure . show) pure

-- | The launch with the test's @PATH@ on top of its own environment
-- (which holds @canopy-fake-repl@ while cabal runs the suite).
withTestPath :: Launch -> IO Launch
withTestPath s = do
  path <- inherited "PATH"
  pure s {environment = path <> s.environment}

-- | The variable as the test has it, or nothing.
inherited :: ByteString -> IO [(ByteString, ByteString)]
inherited k = maybe [] (\v -> [(k, v)]) <$> getEnv k

-- | Start the child, without closing it after: the test does.
spawnOrFail :: Launch -> IO Pty
spawnOrFail = flip spawn size >=> either (assertFailure . show) pure

-- | What the child wrote until the text appears in it, within ten seconds.
readUntil :: Pty -> ByteString -> IO ByteString
readUntil p needle = within ("waiting for " <> show needle) (go "")
  where
    go acc
      | needle `BS.isInfixOf` acc = pure acc
      | otherwise = readSome p >>= maybe (assertFailure ("hung up before " <> show needle <> ": " <> show acc)) (go . (acc <>))

-- | A shell that says it runs and waits for a line, opening nothing (GNU
-- @cat@ opens a pipe of its own, for @splice@).
waiting :: Launch
waiting = child "sh" ["-c", "echo running; read x"]

-- | Wait until 'waiting' runs. Until then the dynamic loader may hold its
-- libraries open.
running :: Pty -> IO ()
running p = void (readUntil p "running")

-- | Everything the child writes until the terminal hangs up, within ten
-- seconds.
readAll :: Pty -> IO ByteString
readAll p = within "waiting for the terminal to hang up" (go "")
  where
    go acc = readSome p >>= maybe (pure acc) (go . (acc <>))

-- | The action's result, or a failure saying what it was doing if that
-- takes more than ten seconds.
within :: String -> IO a -> IO a
within what = timeout 10_000_000 >=> maybe (assertFailure ("timed out " <> what)) pure

-- | A path under the child's @/proc@ directory.
proc :: Pty -> FilePath -> FilePath
proc p rest = "/proc/" <> show (processId p) <> "/" <> rest

-- | The child's open descriptors, in order.
fdsOf :: Pty -> IO [FilePath]
fdsOf p = sortOn (readMaybe @Int) <$> listDirectory (proc p "fd")

-- | What @/proc/<pid>/stat@ says of the child's session and terminal.
data Stat = Stat {pgrp :: Int, session :: Int, tty :: Int, foreground :: Int}

procStat :: Pty -> IO Stat
procStat p = do
  s <- decodeUtf8 <$> readFileBS (proc p "stat")
  -- After the command's closing parenthesis: state, ppid, pgrp, session,
  -- tty_nr, tpgid.
  case words (T.takeWhileEnd (/= ')') s) of
    _ : _ : g : sid : t : fg : _
      | Just st <- Stat <$> readMaybe (toString g) <*> readMaybe (toString sid) <*> readMaybe (toString t) <*> readMaybe (toString fg) ->
          pure st
    _ -> assertFailure ("unreadable stat: " <> toString s)

-- | How many OS threads the test has.
osThreads :: IO Integer
osThreads = do
  st <- status "/proc/self/status"
  l <- maybe (assertFailure "no Threads line") pure (find ("Threads:" `T.isPrefixOf`) st)
  maybe (assertFailure ("unreadable: " <> toString l)) pure (readMaybe (toString (T.drop 8 l)))

-- | A @/proc@ status file's lines.
status :: FilePath -> IO [Text]
status path = lines . decodeUtf8 <$> readFileBS path

-- | A status file's hexadecimal field.
field :: Text -> [Text] -> Maybe Integer
field name ls = do
  l <- find ((name <> ":") `T.isPrefixOf`) ls
  case readHex (toString (T.strip (T.drop (T.length name + 1) l))) of
    [(n, "")] -> Just n
    _ -> Nothing

-- | Whether a status file's signal mask has the signal: signal n is bit
-- n - 1.
hasSignal :: Signal -> Maybe Integer -> Bool
hasSignal sig = maybe False (`testBit` (fromIntegral sig - 1))
