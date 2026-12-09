-- | "Tendril.Run"'s driver on a pseudo-terminal the test plays the host of
-- (DESIGN.md §5.8, §11.2): keys written to the master, what the driver
-- draws fed to a libghostty terminal and read back as its screen. The
-- probe is not answered, so the driver takes the host to have none of what
-- it asks (no kitty keyboard, no synchronized output) and reads legacy
-- keys.
module Test.Tendril.Run (tests) where

import Control.Concurrent (forkFinally, forkIO, threadDelay)
import Control.Exception (IOException, finally, throw, throwIO, try)
import Data.ByteString qualified as BS
import Data.Text qualified as T
import Effectful (Eff, IOE, Limit (..), Persistence (..), UnliftStrategy (..), runEff, withEffToIO, (:>))
import Effectful qualified
import Effectful.Dispatch.Dynamic (interpret)
import System.IO.Error (userError)
import System.Posix.Signals (raiseSignal)
import System.Posix.Signals.Exts (sigWINCH)
import System.Posix.Types (Fd (..))
import System.Timeout (timeout)
import Tendril.Editor (Candidate (..), CompletionList (..))
import Tendril.Effect
import Tendril.Render.Doc (doc)
import Tendril.Render.Doc qualified as Doc
import Tendril.Render.Grid (GridPos (..))
import Tendril.Render.Style (plain)
import Tendril.Run (Settings (..), defaultSettings, runLineEditor)
import Tendril.Term.Tty (Received (..), receive)
import Tendril.Text.Units (offset, range)
import Tendril.Text.Width (WidthMode (..))
import Tendril.Widget.Prompt (textPrompt)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))
import Test.Tendril.Render.Host (Host (..), host, hostResized)
import Test.Tendril.Term.Pty (c_set_size, hostSend, withPty)
import Test.Tendril.Term.Pty qualified as Pty

tests :: TestTree
tests =
  testGroup
    "Tendril.Run"
    [ testCase "an input is read, and stays on the screen with the cursor below it" $ do
        (rs, out) <- session runNoCompleter (\s -> s.keys "hello\r") (replicateM 1 (readInput prompt))
        rs @?= [Submitted "hello"]
        h <- host CodePoints 80 24 out
        (T.lines (T.stripEnd h.text), h.cursor) @?= (["> hello"], Just (GridPos 1 (offset 0))),
      testCase "keys typed after Enter go to the next input" $ do
        (rs, out) <- session runNoCompleter (\s -> s.keys "one\rtwo\r") (replicateM 2 (readInput prompt))
        rs @?= [Submitted "one", Submitted "two"]
        screenOf out >>= (@?= ["> one", "> two"]),
      testCase "C-c interrupts, and C-d on an empty input ends input" $ do
        (rs, _) <- session runNoCompleter (\s -> s.keys "abc\ETX" >> s.keys "\EOT") (replicateM 2 (readInput prompt))
        rs @?= [Interrupted, Eof],
      testCase "the history is recorded and recalled with up" $ do
        (rs, _) <- session runNoCompleter (\s -> s.keys "first\r" >> s.keys "\ESC[A\r") (replicateM 2 (readInput prompt))
        rs @?= [Submitted "first", Submitted "first"],
      testCase "a commit is printed above the input being typed" $ do
        go <- newEmptyMVar
        let body :: (IOE :> es, LineEditor :> es) => Eff es ReadResult
            body = do
              withEffToIO (ConcUnlift Persistent (Limited 1)) $ \u ->
                void (forkIO (takeMVar go >> u (commit (doc [Doc.text "output"]))))
              readInput prompt
            script s = do
              s.keys "ab"
              s.waitFor (elem "> ab")
              putMVar go ()
              s.waitFor (\ls -> take 2 ls == ["output", "> ab"])
              s.keys "c\r"
        (r, out) <- session runNoCompleter script body
        r @?= Submitted "abc"
        screenOf out >>= (@?= ["output", "> abc"]),
      testCase "a commit between inputs is printed where the cursor is" $ do
        (rs, out) <- session runNoCompleter (\s -> s.keys "a\r" >> s.waitFor (elem "between") >> s.keys "b\r") $ do
          a <- readInput prompt
          commit (doc [Doc.text "between"])
          b <- readInput prompt
          pure [a, b]
        rs @?= [Submitted "a", Submitted "b"]
        screenOf out >>= (@?= ["> a", "between", "> b"]),
      testCase "a completer that answers late does not hold up typing, and its stale answer is dropped" $ do
        asked <- newEmptyMVar
        answer <- newEmptyMVar
        let script s = do
              s.keys "ab\t"
              takeMVar asked
              s.keys "c"
              s.waitFor (elem "> abc")
              putMVar answer (CompletionList (rangeTo 2) [Candidate "abzzz" Nothing])
              threadDelay 100_000
              s.keys "\r"
        (r, out) <- session (gated asked answer) script (readInput prompt)
        r @?= Submitted "abc"
        screenOf out >>= (@?= ["> abc"]),
      testCase "a completer that answers late for the text still there completes it" $ do
        asked <- newEmptyMVar
        answer <- newEmptyMVar
        let script s = do
              s.keys "ab\t"
              takeMVar asked
              threadDelay 50_000
              putMVar answer (CompletionList (rangeTo 2) [Candidate "abzzz" Nothing])
              s.waitFor (elem "> abzzz")
              s.keys "\r"
        (r, _) <- session (gated asked answer) script (readInput prompt)
        r @?= Submitted "abzzz",
      -- Regression 79 (DESIGN.md §5.8, D45): a completion asked for stayed
      -- wanted after its text changed, and the completer, taking completions
      -- first, answered it, to be dropped, before the hint for the text there.
      testCase "regression 79: a completion for a text since changed is never asked" $ do
        asked <- newEmptyMVar
        release <- newEmptyMVar
        calls <- newIORef []
        let note :: (IOE :> es) => Text -> Eff es ()
            note c = Effectful.liftIO (atomicModifyIORef' calls (\cs -> (cs <> [c], ())))
            completer :: (IOE :> es) => Eff (Completer : es) a -> Eff es a
            completer = interpret $ \_ -> \case
              Completions _ b at -> do
                note ("completions " <> toText b)
                pure (CompletionList (range at at) [])
              Suggestion _ b -> do
                note ("hint " <> toText b)
                when (toText b == "a") $ Effectful.liftIO (putMVar asked () >> takeMVar release)
                pure Nothing
            script s = do
              s.keys "a"
              takeMVar asked
              s.keys "\tb"
              s.waitFor (elem "> ab")
              threadDelay 100_000
              putMVar release ()
              threadDelay 200_000
              s.keys "\r"
        (r, _) <- session completer script (readInput prompt)
        r @?= Submitted "ab"
        readIORef calls >>= (@?= ["hint a", "hint ab"]),
      -- Regression 81 (DESIGN.md §5.8): a read an exception ended left its
      -- region drawn and its state unsaved, so a commit printed above an
      -- input nobody was reading, and the next read started empty.
      testCase "regression 81: a read a timeout ends erases its input, and the next goes on with it" $ do
        let body :: (IOE :> es, LineEditor :> es) => Eff es (Maybe ReadResult, ReadResult)
            body = do
              timedOut <- withEffToIO SeqUnlift $ \u -> timeout 1_000_000 (u (readInput prompt))
              commit (doc [Doc.text "output"])
              (timedOut,) <$> readInput prompt
            script :: Host' -> IO ()
            script s = do
              s.keys "ab"
              s.waitFor (elem "> ab")
              s.waitFor (\ls -> take 2 ls == ["output", "> ab"])
              s.keys "c\r"
        (rs, out) <- session runNoCompleter script body
        rs @?= (Nothing, Submitted "abc")
        screenOf out >>= (@?= ["output", "> abc"]),
      -- Regression 86 (DESIGN.md §5.8, D46): tendril-demo committed its
      -- echo after readInput returned, by when the region was released, so
      -- a commit from its timer could print between the input and the echo.
      -- That window cannot be arranged from here; the echo is now in the
      -- input's own draw, under the screen lock, which this case shows.
      testCase "regression 86: what a prompt prints after a submitted input is drawn with it" $ do
        let echoing = (promptSpec (textPrompt plain "> ")) {afterSubmit = \t -> Just (doc [Doc.text ("=> " <> t)])}
            body :: (LineEditor :> es) => Eff es [ReadResult]
            body = do
              a <- readInput echoing
              b <- readInput echoing
              commit (doc [Doc.text "out"])
              pure [a, b]
            script s = s.keys "one\r" >> s.waitFor (elem "=> one") >> s.keys "\ETX"
        (rs, out) <- session runNoCompleter script body
        rs @?= [Submitted "one", Interrupted]
        -- The interrupted input stays, as typed, with nothing after it.
        screenOf out >>= (@?= ["> one", "=> one", ">", "out"]),
      -- Regression 89 (DESIGN.md §5.8, D46): a prompt's afterSubmit was
      -- evaluated in the input's draw, after the editor had moved past the
      -- submit, so one that threw lost the input: erased from the screen and
      -- the editor, the next read started empty. It is evaluated first now,
      -- and one that throws ends the read as any exception does.
      testCase "regression 89: an afterSubmit that throws ends the read, and the next submits the input again" $ do
        let throwing = (promptSpec (textPrompt plain "> ")) {afterSubmit = \_ -> Just (doc [Doc.text (throw (userError "afterSubmit"))])}
            echoing = (promptSpec (textPrompt plain "> ")) {afterSubmit = \t -> Just (doc [Doc.text ("=> " <> t)])}
            body :: (IOE :> es, LineEditor :> es) => Eff es (Bool, ReadResult)
            body = do
              thrown <- withEffToIO SeqUnlift $ \u -> try @IOException (u (readInput throwing))
              commit (doc [Doc.text "output"])
              (isLeft thrown,) <$> readInput echoing
            script s = s.keys "one\r" >> s.waitFor (elem "=> one")
        (rs, out) <- session runNoCompleter script body
        rs @?= (True, Submitted "one")
        screenOf out >>= (@?= ["output", "> one", "=> one"]),
      testCase "made narrower, the input is drawn again at the new width, with nothing left over" $ do
        cut <- newIORef 0
        let script s = do
              s.keys "abcdefghij"
              s.waitFor (elem "> abcdefghij")
              threadDelay 100_000
              writeIORef cut . BS.length =<< s.output
              void (c_set_size (let Fd fd = s.slave in fd) 24 6 0 0)
              raiseSignal sigWINCH
              threadDelay 200_000
              s.keys "\r"
        (r, out) <- session runNoCompleter script (readInput prompt)
        r @?= Submitted "abcdefghij"
        n <- readIORef cut
        h <- hostResized CodePoints 80 24 (BS.take n out) 6 (BS.drop n out)
        T.lines (T.stripEnd h.text) @?= ["> abcd", "efghij"],
      -- Regression 80 (DESIGN.md §5.8, D43): a commit drew at the width the
      -- editor's thread had last seen, so one made after the host narrowed
      -- but before the resize was read erased from where the region's first
      -- row had been, not where the host's reflow put it. The size is set
      -- here with no SIGWINCH, so only the commit can see it.
      testCase "regression 80: a commit after a resize the editor has not seen is drawn at the new width" $ do
        cut <- newIORef 0
        go <- newEmptyMVar
        let body :: (IOE :> es, LineEditor :> es) => Eff es ReadResult
            body = do
              withEffToIO (ConcUnlift Persistent (Limited 1)) $ \u ->
                void (forkIO (takeMVar go >> u (commit (doc [Doc.text "out"]))))
              readInput prompt
            script s = do
              s.keys "abcdefghij"
              s.waitFor (elem "> abcdefghij")
              threadDelay 100_000
              writeIORef cut . BS.length =<< s.output
              void (c_set_size (let Fd fd = s.slave in fd) 24 6 0 0)
              putMVar go ()
              threadDelay 200_000
              s.keys "\r"
        (r, out) <- session runNoCompleter script body
        r @?= Submitted "abcdefghij"
        n <- readIORef cut
        h <- hostResized CodePoints 80 24 (BS.take n out) 6 (BS.drop n out)
        T.lines (T.stripEnd h.text) @?= ["out", "> abcd", "efghij"]
    ]
  where
    prompt = promptSpec (textPrompt plain "> ")
    -- The text's first code points, which a completion replaces.
    rangeTo n = range (offset 0) (offset n)

-- | The test's side of a session: keys to the driver, and what it drew.
data Host' = Host'
  { -- | type these bytes
    keys :: ByteString -> IO (),
    -- | wait until the screen's lines say so
    waitFor :: ([Text] -> Bool) -> IO (),
    -- | what the driver has drawn so far
    output :: IO ByteString,
    -- | the terminal's slave end, the driver's
    slave :: Fd
  }

-- | Run a body under the driver on a fresh 80 × 24 pseudo-terminal, with a
-- history in memory and this completer, while the script plays the host;
-- then give the body's result and everything the driver drew.
session ::
  (forall es a. (IOE :> es) => Eff (Completer : es) a -> Eff es a) ->
  (Host' -> IO ()) ->
  (forall es. (IOE :> es, LineEditor :> es) => Eff es r) ->
  IO (r, ByteString)
session completer script body = withPty $ \master slave -> do
  void (c_set_size (let Fd fd = slave in fd) 24 80 0 0)
  out <- newIORef ""
  stop <- newIORef False
  readerDone <- newEmptyMVar
  -- The collector says it is done however it ends, so a receive that
  -- throws fails the test rather than hang its cleanup.
  let collect =
        readIORef stop >>= \case
          True -> pass
          False ->
            receive (Pty.tty master) (Just 20_000) >>= \case
              Bytes bs -> atomicModifyIORef' out (\o -> (o <> bs, ())) >> collect
              Closed -> pass
              Quiet -> collect
      settings = defaultSettings {tty = Pty.tty slave, probeTimeout = 100_000}
      h =
        Host'
          { keys = hostSend master,
            waitFor = \ok -> do
              found <- timeout 5_000_000 . fix $ \again -> do
                o <- readIORef out
                ls <- screenOf o
                unless (ok ls) (threadDelay 20_000 >> again)
              when (isNothing found) $ do
                o <- readIORef out
                ls <- screenOf o
                assertFailure ("the screen never showed it: " <> show ls),
            output = readIORef out,
            slave
          }
  _ <- forkFinally collect (putMVar readerDone)
  result <- newEmptyMVar
  _ <- forkIO (try @SomeException (runEff (fst <$> runHistoryPure [] (completer (runLineEditor settings body)))) >>= putMVar result)
  flip finally (writeIORef stop True >> takeMVar readerDone >>= either throwIO pure) $ do
    -- The driver is up once it has drawn its first prompt.
    h.waitFor (any (">" `T.isPrefixOf`))
    script h
    r <-
      timeout 5_000_000 (takeMVar result)
        >>= maybe (assertFailure "the driver never returned") (either throwIO pure)
    threadDelay 100_000
    o <- readIORef out
    pure (r, o)

-- | The screen's lines, as an 80 × 24 libghostty host shows the bytes,
-- without the blank ones at the end.
screenOf :: ByteString -> IO [Text]
screenOf bs = T.lines . T.stripEnd . (.text) <$> host CodePoints 80 24 bs

-- | A completer that says it was asked, then waits for the test's answer.
gated :: (IOE :> es) => MVar () -> MVar CompletionList -> Eff (Completer : es) a -> Eff es a
gated asked answer = interpret $ \_ -> \case
  Completions {} -> Effectful.liftIO (putMVar asked () >> takeMVar answer)
  Suggestion {} -> pure Nothing
