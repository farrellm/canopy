-- | The child as an effect (DESIGN.md §6.3): 'runChildPty' against
-- @canopy-fake-repl@ and @cat@ on real terminals, and 'runChildScripted'.
module Test.Canopy.Child (tests) where

import Canopy.Child
  ( Child,
    Script (..),
    ScriptError (..),
    Sent (..),
    Step (..),
    channelFrame,
    endSubmissions,
    foreground,
    interrupt,
    resize,
    runChildPty,
    runChildScripted,
    send,
    sendUnechoed,
    settings,
    spawn,
    submit,
  )
import Canopy.Child.Model
  ( ChildEvent (..),
    ChildFailure (..),
    ChildId (..),
    Launch (..),
    SpawnError (..),
    Termios (canonical, echo, echoNewline),
  )
import Control.Concurrent (forkIO, forkIOWithUnmask, killThread, threadDelay)
import Control.Concurrent.STM (TBQueue, flushTBQueue, newTBQueueIO, readTBQueue, writeTBQueue)
import Control.Exception (finally, throwIO)
import Data.ByteString qualified as BS
import Effectful (Eff, IOE, runEff, runPureEff, (:>))
import Effectful.Error.Static (runErrorNoCallStack)
import Effectful.State.Static.Local (modify, runState)
import System.Directory (doesDirectoryExist)
import System.Exit (ExitCode (..))
import System.IO.Error (userError)
import System.Posix.Process (ProcessStatus (..))
import System.Posix.Signals (sigHUP, sigINT)
import System.Timeout (timeout)
import Tendril.Term.Input (Size (..))
import Test.Canopy.App.Support (withEffTimeout)
import Test.Canopy.Child.Pty (child, size, withTestPath)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertFailure, testCase, (@?=))

tests :: TestTree
tests =
  testGroup
    "Canopy.Child"
    [ testGroup "runChildPty" pty,
      testGroup "runChildScripted" scripted
    ]

pty :: [TestTree]
pty =
  [ testCase "the fake REPL's prompt, its echoed input and its output come through, framed" $
      withChildren 64 $ \q -> do
        cid <- spawnOk (fakeRepl [])
        e0 <- liftIO (event q)
        liftIO $ case e0 of
          TermiosChanged c t -> do
            c @?= cid
            (t.canonical, t.echo) @?= (True, True)
          e -> assertFailure ("first event: " <> show e)
        _ <- liftIO (outputUntil q cid (mark "B"))
        send cid "hello\r"
        out <- liftIO (outputUntil q cid (mark "D;0"))
        liftIO $ out `startsWith` ("hello\r\n" <> mark "C" <> "=> hello\r\n" <> mark "D;0")
        send cid "exit 3\r"
        liftIO (endOf q cid) >>= liftIO . (@?= Just (Exited (ExitFailure 3))),
    testCase "a submission travels on the side channel, as one frame, unechoed" $
      withChildren 64 $ \q -> do
        cid <- spawnOk (fakeRepl ["--channel"]) {sideChannel = True}
        _ <- liftIO (outputUntil q cid (mark "B"))
        submit cid "a\nb"
        out <- liftIO (outputUntil q cid (mark "D;0"))
        liftIO $ out `startsWith` (mark "C" <> "=> a\r\n=> b\r\n" <> mark "D;0"),
    testCase "the end of submissions reaches the child after those sent before it" $
      withChildren 64 $ \q -> do
        cid <- spawnOk (fakeRepl ["--channel"]) {sideChannel = True}
        _ <- liftIO (outputUntil q cid (mark "B"))
        submit cid "flood 3000"
        endSubmissions cid
        endSubmissions cid
        _ <- liftIO (outputUntil q cid "line 3000\r\n")
        liftIO (endOf q cid) >>= liftIO . (@?= Just (Exited ExitSuccess)),
    testCase "a submission to a child with no side channel fails" $
      withChildren 64 $ \q -> do
        cid <- spawnOk (fakeRepl [])
        submit cid "x"
        liftIO (failureOf q cid) >>= liftIO . (@?= NoChannel),
    -- D28: with the writes on the caller's thread, this deadlocks. The
    -- child floods its output while the test writes more than the terminal
    -- holds; the reader blocks on the full queue, which the test drains
    -- only once its sends return. The child reads every line before the
    -- last, which exits; their echoes may land inside its own writes, so
    -- its replies are not counted.
    testCase "a submission larger than the terminal's buffer, sent while the child writes, does not deadlock" $
      withChildren 1 $ \q -> do
        cid <- spawnOk (fakeRepl [])
        let big = BS.concat (replicate 2000 (BS.replicate 500 0x78 <> "\r"))
        sent <- withEffTimeout 2_000_000 $ do
          send cid "flood 20000\r"
          send cid big
          send cid "exit 7\r"
        liftIO $ sent @?= Just ()
        (outs, end) <- liftIO (drainUntilEnd q cid)
        liftIO $ do
          end @?= Just (Exited (ExitFailure 7))
          assertBool "the flood's last line" ("line 20000\r\n" `BS.isInfixOf` BS.concat outs),
    testCase "unechoed text reaches the child, and the echo is put back after" $
      withChildren 64 $ \q -> do
        cid <- spawnOk (child "cat" [])
        sendUnechoed cid "quiet\n"
        send cid "loud\n"
        outs <- liftIO (outputWhile q cid (\o -> count "loud\r\n" o < 2 || count "quiet\r\n" o < 1))
        liftIO $ do
          count "loud\r\n" (BS.concat outs) @?= 2
          count "quiet\r\n" (BS.concat outs) @?= 1,
    -- Regression 176 (DESIGN.md §7.4): the echo was put back before the line
    -- discipline had taken the text, one time in five on a busy machine. Its
    -- workers are kept busy here by other children's output.
    testCase "regression 176: unechoed text is not echoed on a busy machine" $
      withChildren 64 $ \q -> do
        noise <- replicateM 4 (spawnOk (child "sh" ["-c", "exec timeout 20 yes"]))
        cid <- spawnOk (child "cat" [])
        let inputs = ["in" <> show i <> ";\r" | i <- [1 .. 300 :: Int]]
        traverse_ (sendUnechoed cid) inputs
        send cid "\EOT"
        out <- liftIO (BS.concat . fst <$> drainUntilEnd q cid)
        traverse_ interrupt noise
        liftIO $ do
          count "in" out @?= 300
          count "\r\n" out @?= 600,
    testCase "the lines of an unechoed text are unechoed, each sent once the child has read the last" $
      withChildren 64 $ \q -> do
        cid <- spawnOk (child "sh" ["-c", "while read x; do sleep 0.02; echo \"got:$x\"; done"])
        sendUnechoed cid "a1\ra2\r\ra3\r"
        out <- liftIO (outputUntil q cid "got:a3\r\n")
        liftIO $ count "a" out @?= 3,
    -- Its settings are not touched, and it gets all the bytes.
    testCase "unechoed text is only written to a child that reads keys" $
      withChildren 64 $ \q -> do
        cid <- spawnOk (child "sh" ["-c", "stty raw -echo; echo up; head -c 5 | od -An -tx1; echo over"])
        _ <- liftIO (outputUntil q cid "up")
        sendUnechoed cid "a\rb\rc"
        out <- liftIO (outputUntil q cid "over")
        liftIO $ assertBool (show out) ("61 0d 62 0d 63" `BS.isInfixOf` out),
    -- DESIGN.md §7.4: why a longer line is refused.
    testCase "the line discipline cuts a line over 4095 bytes" $
      withChildren 64 $ \q -> do
        cid <- spawnOk (child "sh" ["-c", "head -n 1 | wc -c; head -n 1 | wc -c; echo over"])
        for_ [4095, 5000] $ \n -> sendUnechoed cid (BS.replicate n 0x78 <> "\r")
        out <- liftIO (outputUntil q cid "over")
        liftIO $ filter (not . BS.null) (BS.split 0x0A (BS.filter (/= 0x0D) out)) @?= ["4096", "4096", "over"],
    -- Regression 97 (DESIGN.md §14.2): the restore put ECHO back though the
    -- child had cleared it during the write. The lines after the first are
    -- sent once the child, having read that, has changed its settings.
    testCase "regression 97: settings the child changes during an unechoed write stay" $
      withChildren 64 $ \q -> do
        cid <- spawnOk (child "sh" ["-c", "read x; stty -echo -isig; head -n 50 >/dev/null; sleep 0.2; if stty -a | grep -qw -- -echo; then echo QUIET; else echo LOUD; fi"])
        sendUnechoed cid ("go\n" <> BS.concat (replicate 50 (BS.replicate 99 0x78 <> "\n")))
        out <- liftIO (BS.concat <$> outputWhile q cid (\o -> not ("QUIET" `BS.isInfixOf` o || "LOUD" `BS.isInfixOf` o)))
        liftIO $ assertBool (show (BS.takeEnd 40 out)) ("QUIET" `BS.isInfixOf` out),
    -- Regression 98 (DESIGN.md §6.3): the reader reported the settings an
    -- unechoed write makes as the child's, so a submission looked like a
    -- password prompt until the child's next output. The child writes while
    -- the lines are sent.
    testCase "regression 98: an unechoed write's own settings are not reported as the child's" $
      withChildren 64 $ \q -> do
        cid <- spawnOk (child "sh" ["-c", "read x; echo busy; sleep 0.3; head -n 50 >/dev/null; echo over"])
        sendUnechoed cid ("go\n" <> BS.concat (replicate 50 (BS.replicate 99 0x78 <> "\n")))
        es <- liftIO (eventsUntilEnd q)
        liftIO $ [(t.echo, t.echoNewline) | TermiosChanged _ t <- es] @?= [(True, False)],
    -- Regression 171 (DESIGN.md §6.3): they came after it, so an input queued for
    -- the prompt in that output was not pasted, but sent line by line.
    testCase "regression 171: settings that changed before an output are reported before it" $
      withChildren 64 $ \q -> do
        cid <- spawnOk (child "sh" ["-c", "read x; stty -icanon -echo; echo raw; read y"])
        send cid "go\r"
        let upTo acc =
              event q >>= \case
                Output _ bs | "raw" `BS.isInfixOf` bs -> pure acc
                TermiosChanged _ t -> upTo (t.canonical : acc)
                _ -> upTo acc
        told <- liftIO (upTo [])
        liftIO $ viaNonEmpty head told @?= Just False,
    -- The child writes nothing after the change, so no event says so (§6.4).
    testCase "settings are read as they are now, and are none of a child that has ended" $
      withChildren 64 $ \q -> do
        cid <- spawnOk (child "sh" ["-c", "echo ready; read x; stty -echo; read y"])
        _ <- liftIO (outputUntil q cid "ready")
        send cid "a\n"
        let silent (n :: Int) = do
              set <- settings cid
              if n == 0 || fmap (.echo) set == Just False then pure set else liftIO (threadDelay 10_000) >> silent (n - 1)
        set <- silent 500
        liftIO $ fmap (.echo) set @?= Just False
        send cid "b\n"
        _ <- liftIO (eventsUntilEnd q)
        settings cid >>= liftIO . (@?= Nothing)
        foreground cid >>= liftIO . (@?= Nothing),
    testCase "a command that a shell runs has the terminal in its place" $
      withChildren 64 $ \q -> do
        cid <- spawnOk (child "sh" ["-c", "set -m; echo one; read x; (echo two; read x); echo three; read x"])
        let at t = liftIO (outputUntil q cid t) >> foreground cid
        shell <- at "one"
        send cid "a\n"
        job <- at "two"
        send cid "b\n"
        after <- at "three"
        liftIO $ do
          assertBool "the shell has it" (isJust shell)
          assertBool "the command has it" (isJust job && job /= shell)
          after @?= shell,
    testCase "a resize reaches the child" $
      withChildren 64 $ \q -> do
        cid <- spawnOk (child "sh" ["-c", "read x; stty size"])
        resize cid Size {columns = 100, rows = 30, width = 0, height = 0}
        send cid "go\n"
        _ <- liftIO (outputUntil q cid "30 100")
        pass,
    testCase "what is sent to a child that has ended is dropped" $
      withChildren 64 $ \q -> do
        cid <- spawnOk (child "sh" ["-c", "exit 0"])
        liftIO (endOf q cid) >>= liftIO . (@?= Just (Exited ExitSuccess))
        send cid "late\n"
        submit cid "late"
        resize cid Size {columns = 1, rows = 1, width = 0, height = 0},
    -- Regression 96 (DESIGN.md §6.3): the reader said 'Ended' before the
    -- child was forgotten and its writer stopped, so a write queued in
    -- between was taken, and its failure came after the child's last event.
    -- The sink holds the reader at 'Ended' while the test writes.
    testCase "regression 96: nothing comes after a child's end" $ do
      q <- newTBQueueIO 64
      atEnd <- newEmptyMVar
      release <- newEmptyMVar
      let sink e = do
            atomically (writeTBQueue q e)
            when (isEnded e) (putMVar atEnd () >> readMVar release)
      r <- timeout 30_000_000 . runEff . runChildPty sink $ do
        cid <- spawnOk (child "sh" ["-c", "exit 0"])
        liftIO (takeMVar atEnd)
        submit cid "late"
        send cid "late\n"
        liftIO (threadDelay 200_000 >> putMVar release ())
      r @?= Just ()
      es <- atomically (flushTBQueue q)
      drop 1 (dropWhile (not . isEnded) es) @?= [],
    -- Regression 99 (DESIGN.md §6.3): a child whose terminal had hung up was
    -- forgotten before it was closed, so the interpreter did not wait for it:
    -- its 'Ended' came after the interpreter had returned. The child closes
    -- its terminal and lives on, past the interpreter's scope.
    testCase "regression 99: the sink is not called after the interpreter ends" $ do
      over <- newTVarIO False
      late <- newTVarIO []
      heard <- newEmptyMVar
      let sink e = do
            o <- readTVarIO over
            when o $ atomically (modifyTVar' late (e :))
            case e of
              Output _ _ -> void (tryPutMVar heard ())
              _ -> pass
      r <- timeout 30_000_000 . runEff . runChildPty sink $ do
        _ <- spawnOk (child "sh" ["-c", "trap '' HUP; echo up; exec sleep 0.6 </dev/null >/dev/null 2>&1"])
        liftIO (takeMVar heard >> threadDelay 200_000)
      r @?= Just ()
      atomically (writeTVar over True)
      threadDelay 1_000_000
      readTVarIO late >>= (@?= []),
    -- Regression 100 (DESIGN.md §6.3): one writer served the terminal and the
    -- side channel in order, so an interrupt waited behind a submission the
    -- child was not reading, and never reached it. The frame is larger than
    -- the pipe holds, and the child never reads it.
    testCase "regression 100: an interrupt reaches a child that is not reading its side channel" $
      withChildren 64 $ \q -> do
        cid <- spawnOk (child "sh" ["-c", "echo up; exec sleep 20"]) {sideChannel = True}
        _ <- liftIO (outputUntil q cid "up\r\n")
        submit cid (BS.replicate 200_000 0x78)
        send cid "\x03"
        liftIO (endOf q cid) >>= liftIO . (@?= Just (Terminated sigINT False)),
    -- Regression 101 (DESIGN.md §6.3): a second exception, while the
    -- interpreter waited for its children to exit, ended the wait, so
    -- 'runChildPty' returned with a child that ignores the hang-up running.
    testCase "regression 101: a second exception does not leave a child running" $ do
      q <- newTBQueueIO 64
      ended <- newEmptyMVar
      runner <- forkIOWithUnmask $ \unmask ->
        unmask
          ( runEff . runChildPty (atomically . writeTBQueue q) $ do
              _ <- spawnOk (child "sh" ["-c", "trap '' HUP; echo $$; exec sleep 20"])
              liftIO (forever (threadDelay 1_000_000))
          )
          `finally` putMVar ended ()
      out <- BS.concat <$> outputWhile q (ChildId 0) (not . BS.isInfixOf "\n")
      let pid = decodeUtf8 (BS.takeWhile (/= 0x0D) out) :: String
      -- killThread returns once the exception is raised, so the second, sent
      -- from another thread, arrives in the grace.
      killThread runner
      threadDelay 200_000
      _ <- forkIO (killThread runner)
      timeout 10_000_000 (takeMVar ended) >>= (@?= Just ())
      doesDirectoryExist ("/proc/" <> pid) >>= (@?= False),
    -- Regression 102 (DESIGN.md §6.2): the interrupt was a byte at the end of
    -- what was sent to the terminal, so it never reached a child that was not
    -- reading it. The child ignores its terminal until the interrupt ends its
    -- sleep, and then reads: nothing from before it, all from after.
    testCase "regression 102: an interrupt reaches a child that is not reading its terminal" $
      withChildren 64 $ \q -> do
        cid <- spawnOk (child "sh" ["-c", "stty -echo; trap 'echo caught' INT; echo up; sleep 20; while read x; do echo \"got:$x\"; done"])
        _ <- liftIO (outputUntil q cid "up\r\n")
        sendUnechoed cid (BS.concat (replicate 2000 (BS.replicate 99 0x78 <> "\n")))
        send cid "queued\n"
        liftIO (threadDelay 200_000)
        interrupt cid
        send cid "after\n"
        out <- liftIO (outputUntil q cid "got:after\r\n")
        liftIO $ snd (BS.breakSubstring "got:" out) @?= "got:after\r\n",
    -- The flush must not wait for a child that is blocked writing, as one
    -- that floods its output is while the sink holds the reader back.
    testCase "an interrupt reaches a child that is blocked writing" $
      withChildren 1 $ \q -> do
        cid <- spawnOk (child "yes" [])
        _ <- liftIO (outputUntil q cid "y\r\n")
        liftIO (threadDelay 200_000)
        interrupt cid
        liftIO (endOf q cid) >>= liftIO . (@?= Just (Terminated sigINT False)),
    -- Regression 104 (DESIGN.md §6.2): the signal alone left output that
    -- Ctrl-S had stopped stopped, which the interrupt character restarts, so
    -- the child blocked writing its reply.
    testCase "regression 104: an interrupt restarts output that Ctrl-S stopped" $
      withChildren 64 $ \q -> do
        cid <- spawnOk (child "sh" ["-c", "stty -echo ixon; trap 'echo caught' INT; echo up; sleep 20; read x"])
        _ <- liftIO (outputUntil q cid "up\r\n")
        send cid "\x13"
        liftIO (threadDelay 200_000)
        interrupt cid
        _ <- liftIO (outputUntil q cid "caught\r\n")
        pass,
    testCase "an interrupt is the byte to a child that reads keys itself" $
      withChildren 64 $ \q -> do
        cid <- spawnOk (child "sh" ["-c", "stty raw -echo; echo up; head -c 1 | od -An -tx1"])
        _ <- liftIO (outputUntil q cid "up\n")
        interrupt cid
        _ <- liftIO (outputUntil q cid " 03")
        pass,
    -- Regression 105 (DESIGN.md §6.2): the interrupt cut a bracketed paste
    -- short, and its byte was then more of the paste's text. The child reads
    -- nothing until after the interrupt, so the paste cannot all be written.
    testCase "regression 105: an interrupt closes the paste it cut short" $
      withChildren 64 $ \q -> do
        cid <- spawnOk (child "sh" ["-c", "stty raw -echo; echo up; sleep 2; exec cat -v"])
        _ <- liftIO (outputUntil q cid "up\n")
        send cid ("\ESC[200~" <> BS.replicate 1_000_000 0x78 <> "\ESC[201~")
        liftIO (threadDelay 200_000)
        interrupt cid
        out <- liftIO (outputUntil q cid "^C")
        liftIO $ do
          assertBool "the paste is closed before the interrupt" ("x^[[201~^C" `BS.isSuffixOf` out)
          assertBool "the paste was cut short" (BS.count 0x78 out < 1_000_000),
    -- Regression 107 (DESIGN.md §6.2): a terminal with NOFLSH keeps its input
    -- over the signal, so the paste cut short stayed open, and what was sent
    -- after was more of its text.
    testCase "regression 107: an interrupt that keeps the input closes the paste it cut short" $
      withChildren 64 $ \q -> do
        cid <- spawnOk (child "sh" ["-c", "stty -icanon -echo noflsh; trap 'echo caught' INT; echo up; sleep 20; exec cat -v"])
        _ <- liftIO (outputUntil q cid "up\r\n")
        send cid ("\ESC[200~" <> BS.replicate 1_000_000 0x78 <> "\ESC[201~")
        liftIO (threadDelay 200_000)
        interrupt cid
        send cid "after"
        out <- liftIO (outputUntil q cid "after")
        liftIO $ assertBool (show (BS.takeEnd 40 out)) ("x^[[201~after" `BS.isSuffixOf` out),
    -- Regression 103 (DESIGN.md §6.3): a sink that threw on a writer's event
    -- ended the writer alone, and what was sent to it after was lost with no
    -- event to say so.
    testCase "regression 103: a sink that throws in a writer closes the child" $ do
      q <- newTBQueueIO 64
      let sink = \case
            Failed _ _ -> throwIO (userError "regression 103's sink, which throws")
            e -> atomically (writeTBQueue q e)
      r <- timeout 30_000_000 . runEff . runChildPty sink $ do
        cid <- spawnOk (child "sleep" ["20"])
        submit cid "x"
        liftIO (endOf q cid) >>= liftIO . (@?= Just (Terminated sigHUP False))
      r @?= Just (),
    testCase "a child that cannot start is an error, and no child" $
      withChildren 64 $ \_ -> do
        r <- spawn (child "canopy-no-such-program" []) size
        liftIO $ either (.program) (const "") r @?= "canopy-no-such-program",
    testCase "children are numbered in the order they start" $
      withChildren 64 $ \_ -> do
        a <- spawnOk (child "cat" [])
        b <- spawnOk (child "cat" [])
        liftIO $ (a, b) @?= (ChildId 0, ChildId 1)
  ]

scripted :: [TestTree]
scripted =
  [ testCase "a script plays its output, and replies to what it expects" $
      runScripted
        [Runs [Write "p> ", Expect (Sent "x\r"), Write "x\r\n", Exit (Exited ExitSuccess)]]
        ( spawn (child "repl" []) size
            >>= traverse (\cid -> send cid "x\r" >> send cid "dropped, since it exited" >> pure cid)
        )
        @?= ( Right (Right (ChildId 0)),
              [Output (ChildId 0) "p> ", Output (ChildId 0) "x\r\n", Ended (ChildId 0) (Just (Exited ExitSuccess))]
            ),
    testCase "what the script did not expect fails it" $
      fst (runScripted [Runs [Expect (Submitted "a"), Write "never"]] (spawn (child "repl" []) size >>= traverse_ (`send` "b")))
        @?= Left (Unexpected (ChildId 0) (Sent "b") (Just (Expect (Submitted "a")))),
    testCase "a script expects an interrupt" $
      runScripted [Runs [Expect Interrupted, Write "^C"]] (spawn (child "repl" []) size >>= traverse_ interrupt)
        @?= (Right (), [Output (ChildId 0) "^C"]),
    testCase "a child whose steps ran out fails on what it is sent" $
      fst (runScripted [Runs [Write "x"]] (spawn (child "repl" []) size >>= traverse_ (`resize` size)))
        @?= Left (Unexpected (ChildId 0) (Resized size) Nothing),
    testCase "a spawn with no script left fails, and a script may fail to start" $ do
      let e = SpawnError {program = "repl", directory = "/", errno = 2, reason = "No such file or directory"}
      fst (runScripted [Fails e] (spawn (child "repl" []) size)) @?= Right (Left e)
      fst (runScripted [] (spawn (child "repl" []) size)) @?= Left (NoScriptFor (child "repl" [])),
    testCase "the side channel's frame is its length, a newline and the bytes" $
      channelFrame (encodeUtf8 ("é" :: Text)) @?= "2\n\xC3\xA9"
  ]

-- | Run a scripted session, and the events it gave, in order.
runScripted :: [Script] -> (forall es. (Child :> es) => Eff es a) -> (Either ScriptError a, [ChildEvent])
runScripted scripts act =
  second reverse . runPureEff . runState [] . runErrorNoCallStack $
    runChildScripted (\e -> modify (e :)) scripts act

-- * Real children

-- | Run the test with children on real terminals, their events in a queue
-- of the size.
withChildren :: Natural -> (TBQueue ChildEvent -> Eff '[Child, IOE] ()) -> Assertion
withChildren n f = do
  q <- newTBQueueIO n
  r <- timeout 30_000_000 . runEff . runChildPty (atomically . writeTBQueue q) $ f q
  r @?= Just ()

fakeRepl :: [ByteString] -> Launch
fakeRepl = child "canopy-fake-repl"

-- | Start the child, with the test's @PATH@, or fail.
spawnOk :: (Child :> es, IOE :> es) => Launch -> Eff es ChildId
spawnOk l = do
  l' <- liftIO (withTestPath l)
  spawn l' size >>= either (liftIO . assertFailure . show) pure

-- | The next event, within five seconds.
event :: TBQueue ChildEvent -> IO ChildEvent
event q = timeout 5_000_000 (atomically (readTBQueue q)) >>= maybe (assertFailure "no event") pure

-- | The child's output until the bytes appear in it, from the next event on,
-- skipping its settings.
outputUntil :: TBQueue ChildEvent -> ChildId -> ByteString -> IO ByteString
outputUntil q cid needle = go ""
  where
    go acc
      | needle `BS.isInfixOf` acc = pure acc
      | otherwise =
          event q >>= \case
            Output c bs | c == cid -> go (acc <> bs)
            TermiosChanged _ _ -> go acc
            e -> assertFailure ("waiting for " <> show needle <> " after " <> show acc <> ": " <> show e)

-- | The child's output while the condition holds of all of it so far,
-- in order.
outputWhile :: TBQueue ChildEvent -> ChildId -> (ByteString -> Bool) -> IO [ByteString]
outputWhile q cid more = go []
  where
    go acc
      | not (more (BS.concat (reverse acc))) = pure (reverse acc)
      | otherwise =
          event q >>= \case
            Output c bs | c == cid -> go (bs : acc)
            _ -> go acc

-- | The child's status when it ends, skipping what comes before.
endOf :: TBQueue ChildEvent -> ChildId -> IO (Maybe ProcessStatus)
endOf q cid = snd <$> drainUntilEnd q cid

-- | Every output until the child ends, and its status.
drainUntilEnd :: TBQueue ChildEvent -> ChildId -> IO ([ByteString], Maybe ProcessStatus)
drainUntilEnd q cid = go []
  where
    go acc =
      event q >>= \case
        Ended c st | c == cid -> pure (reverse acc, st)
        Output c bs | c == cid -> go (bs : acc)
        _ -> go acc

-- | Every event until a child ends, in order.
eventsUntilEnd :: TBQueue ChildEvent -> IO [ChildEvent]
eventsUntilEnd q = event q >>= \e -> if isEnded e then pure [e] else (e :) <$> eventsUntilEnd q

-- | Whether the event is a child's end.
isEnded :: ChildEvent -> Bool
isEnded = \case
  Ended {} -> True
  _ -> False

-- | The child's next failure, skipping what comes before.
failureOf :: TBQueue ChildEvent -> ChildId -> IO ChildFailure
failureOf q cid =
  event q >>= \case
    Failed c f | c == cid -> pure f
    _ -> failureOf q cid

-- | An OSC 133 mark, as the fake REPL writes it.
mark :: ByteString -> ByteString
mark m = "\ESC]133;" <> m <> "\a"

-- | That the bytes start with the prefix; the next prompt may follow it.
startsWith :: ByteString -> ByteString -> Assertion
startsWith bs prefix = assertBool (show bs <> " starts with " <> show prefix) (prefix `BS.isPrefixOf` bs)

-- | How many times the bytes appear, not overlapping.
count :: ByteString -> ByteString -> Int
count needle = go 0
  where
    go n hay = case BS.breakSubstring needle hay of
      (_, rest)
        | BS.null rest -> n
        | otherwise -> go (n + 1) (BS.drop (BS.length needle) rest)
