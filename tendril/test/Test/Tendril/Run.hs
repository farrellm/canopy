-- | "Tendril.Run"'s driver on a pseudo-terminal the test plays the host of
-- (DESIGN.md §5.8, §11.2): keys written to the master, what the driver
-- draws fed to a libghostty terminal and read back as its screen. The
-- probe is not answered, so the driver takes the host to have none of what
-- it asks (no kitty keyboard, no synchronized output) and reads legacy
-- keys.
module Test.Tendril.Run (tests) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Exception (finally, throwIO, try)
import Data.ByteString qualified as BS
import Data.Text qualified as T
import Effectful (Eff, IOE, Limit (..), Persistence (..), UnliftStrategy (..), runEff, withEffToIO, (:>))
import Effectful qualified
import Effectful.Dispatch.Dynamic (interpret)
import Foreign.C.Types (CInt (..), CUShort (..))
import System.Posix.IO (closeFd)
import System.Posix.IO.ByteString (fdWrite)
import System.Posix.Signals (raiseSignal)
import System.Posix.Signals.Exts (sigWINCH)
import System.Posix.Terminal (openPseudoTerminal)
import System.Posix.Types (Fd (..))
import System.Timeout (timeout)
import Tendril.Editor (Candidate (..), CompletionList (..))
import Tendril.Effect
import Tendril.Render.Doc (doc)
import Tendril.Render.Doc qualified as Doc
import Tendril.Render.Grid (GridPos (..))
import Tendril.Render.Style (plain)
import Tendril.Run (Settings (..), defaultSettings, runLineEditor)
import Tendril.Term.Tty (Received (..), Tty (..), receive)
import Tendril.Text.Units (offset, range)
import Tendril.Text.Width (WidthMode (..))
import Tendril.Widget.Prompt (textPrompt)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))
import Test.Tendril.Render.Host (Host (..), host, hostResized)

foreign import ccall unsafe "tendril_test_set_size"
  c_set_size :: CInt -> CUShort -> CUShort -> CUShort -> CUShort -> IO CInt

tests :: TestTree
tests =
  testGroup
    "Tendril.Run"
    [ testCase "an input is read, and stays on the screen with the cursor below it" $ do
        (rs, out) <- session noCompleter (\s -> s.keys "hello\r") (replicateM 1 (readInput prompt))
        rs @?= [Submitted "hello"]
        h <- host CodePoints 80 24 out
        (T.lines (T.stripEnd h.text), h.cursor) @?= (["> hello"], Just (GridPos 1 (offset 0))),
      testCase "keys typed after Enter go to the next input" $ do
        (rs, out) <- session noCompleter (\s -> s.keys "one\rtwo\r") (replicateM 2 (readInput prompt))
        rs @?= [Submitted "one", Submitted "two"]
        screenOf out >>= (@?= ["> one", "> two"]),
      testCase "C-c interrupts, and C-d on an empty input ends input" $ do
        (rs, _) <- session noCompleter (\s -> s.keys "abc\ETX" >> s.keys "\EOT") (replicateM 2 (readInput prompt))
        rs @?= [Interrupted, Eof],
      testCase "the history is recorded and recalled with up" $ do
        (rs, _) <- session noCompleter (\s -> s.keys "first\r" >> s.keys "\ESC[A\r") (replicateM 2 (readInput prompt))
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
        (r, out) <- session noCompleter script body
        r @?= Submitted "abc"
        screenOf out >>= (@?= ["output", "> abc"]),
      testCase "a commit between inputs is printed where the cursor is" $ do
        (rs, out) <- session noCompleter (\s -> s.keys "a\r" >> s.waitFor (elem "between") >> s.keys "b\r") $ do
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
        (r, out) <- session noCompleter script (readInput prompt)
        r @?= Submitted "abcdefghij"
        n <- readIORef cut
        h <- hostResized CodePoints 80 24 (BS.take n out) 6 (BS.drop n out)
        T.lines (T.stripEnd h.text) @?= ["> abcd", "efghij"]
    ]
  where
    prompt = PromptSpec (textPrompt plain "> ")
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
session completer script body = do
  (master, slave) <- openPseudoTerminal
  void (c_set_size (let Fd fd = slave in fd) 24 80 0 0)
  out <- newIORef ""
  stop <- newIORef False
  readerDone <- newEmptyMVar
  let collect =
        readIORef stop >>= \case
          True -> putMVar readerDone ()
          False ->
            receive (Tty master master) (Just 20_000) >>= \case
              Bytes bs -> atomicModifyIORef' out (\o -> (o <> bs, ())) >> collect
              Closed -> putMVar readerDone ()
              Quiet -> collect
      settings = defaultSettings {tty = Tty slave slave, probeTimeout = 100_000}
      h =
        Host'
          { keys = sendAll master,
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
  _ <- forkIO collect
  result <- newEmptyMVar
  _ <- forkIO (try @SomeException (runEff (fst <$> runHistoryPure [] (completer (runLineEditor settings body)))) >>= putMVar result)
  flip finally (writeIORef stop True >> takeMVar readerDone >> closeFd slave >> closeFd master) $ do
    -- The driver is up once it has drawn its first prompt.
    h.waitFor (any (">" `T.isPrefixOf`))
    script h
    r <-
      timeout 5_000_000 (takeMVar result)
        >>= maybe (assertFailure "the driver never returned") (either throwIO pure)
    threadDelay 100_000
    o <- readIORef out
    pure (r, o)

-- | Write all of the bytes to the master, as the host's keyboard.
sendAll :: Fd -> ByteString -> IO ()
sendAll fd bs = unless (BS.null bs) $ do
  n <- fdWrite fd bs
  sendAll fd (BS.drop (fromIntegral n) bs)

-- | The screen's lines, as an 80 × 24 libghostty host shows the bytes,
-- without the blank ones at the end.
screenOf :: ByteString -> IO [Text]
screenOf bs = T.lines . T.stripEnd . (.text) <$> host CodePoints 80 24 bs

-- | A completer with no completions and no hints.
noCompleter :: Eff (Completer : es) a -> Eff es a
noCompleter = runNoCompleter

-- | A completer that says it was asked, then waits for the test's answer.
gated :: (IOE :> es) => MVar () -> MVar CompletionList -> Eff (Completer : es) a -> Eff es a
gated asked answer = interpret $ \_ -> \case
  Completions {} -> Effectful.liftIO (putMVar asked () >> takeMVar answer)
  Suggestion {} -> pure Nothing
