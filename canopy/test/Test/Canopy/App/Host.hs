-- | The loop's host on a terminal (DESIGN.md §12.2, D52): its frames are
-- drawn by a thread of their own, so a host that takes no bytes holds back
-- neither the events nor, until much of it waits, the output.
module Test.Canopy.App.Host (tests) where

import Canopy.App.Event (Event (..), joinOutput)
import Canopy.App.Host
import Canopy.Child.Model (ChildEvent (..), ChildId (..))
import Canopy.Session.Block (Piece (..))
import Canopy.Session.Line (addPiece, endLine, lineLimit, noLine)
import Control.Concurrent.STM (TBQueue, newTBQueueIO, writeTBQueue)
import Control.Exception (ArithException (..), throwIO, try)
import Data.ByteString qualified as BS
import Effectful (Eff, IOE, UnliftStrategy (..), runEff, withEffToIO)
import System.Timeout (timeout)
import Tendril.Editor (millis)
import Tendril.Term.Input (InputEvent (..), Size (..))
import Tendril.Term.Output (Reflow (..), Sync (..))
import Tendril.Term.Screen (Display (..), newScreen)
import Tendril.Text.Width (WidthMode (..))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))

tests :: TestTree
tests =
  testGroup
    "Canopy.App.Host"
    [ testCase "a burst's output is one event, but another child's and what comes between are not in it" $ do
        let a = FromChild . Output (ChildId 0)
            b = FromChild . Output (ChildId 1)
        joinOutput [a "1", a "2", a "3", HostGone, a "4", b "5", b "6", a "7"] @?= [a "123", HostGone, a "4", b "56", a "7"],
      testCase "a host that takes nothing holds back no event, and gets all of it in the end" $ do
        gate <- newEmptyMVar
        sent <- newIORef []
        let send bs = readMVar gate >> modifyIORef' sent (bs :) >> pure True
        seen <- onHost send $ \q -> do
          commitOutput (piece "one")
          draw Nothing
          -- The first frame is stuck in the host now, or soon.
          commitOutput (piece "two")
          liftIO (atomically (writeTBQueue q HostGone))
          r <- nextEvents True
          liftIO (putMVar gate ())
          draw Nothing
          pure r
        seen @?= Just (Events [HostGone])
        out <- BS.concat . reverse <$> readIORef sent
        let at t = BS.length (fst (BS.breakSubstring t out))
        assertBool (show out) (at "one" < at "two" && at "two" < BS.length out),
      testCase "output waits for a host that takes nothing once much of it does" $ do
        gate <- newEmptyMVar
        r <- onHost (\_ -> True <$ readMVar gate) $ \q -> do
          commitOutput (piece "a")
          draw Nothing
          commitOutput (piece (BS.replicate 5_000_000 0x61))
          liftIO (atomically (writeTBQueue q HostGone))
          -- The event has come, and is not taken while the host is stuck.
          stuck <- withEffToIO SeqUnlift (\run -> timeout 50_000 (run (nextEvents True)))
          liftIO (putMVar gate ())
          liftIO (stuck @?= Nothing)
          nextEvents True
        r @?= Just FrameDue,
      -- Regression 147 (DESIGN.md §12.2): the size is asked of the screen, which
      -- was locked until the host took the frame.
      testCase "regression 147: a new size is told while a host takes nothing" $ do
        gate <- newEmptyMVar
        writing <- newEmptyMVar
        r <- onHost (\_ -> tryPutMVar writing () >> True <$ readMVar gate) $ \q -> do
          commitOutput (piece "a")
          draw Nothing
          liftIO (takeMVar writing)
          liftIO (atomically (traverse_ (writeTBQueue q) [HostInput (millis 0) (Resize (Size 90 24 0 0)), HostGone]))
          told <- withEffToIO SeqUnlift (\run -> timeout 1_000_000 (run (nextEvents True)))
          liftIO (putMVar gate ())
          pure told
        r @?= Just (Just (Events [HostGone, HostResized (Size 80 24 0 0)])),
      testCase "the start of a line is held until its end, or nothing will continue it" $ do
        let part vt = Piece {vt, wraps = True, continues = True}
            -- What is on the host after a frame.
            sentBy act = do
              sent <- newIORef []
              r <- onHost (\bs -> True <$ modifyIORef' sent (bs :)) $ \_ -> act >> draw Nothing
              r @?= Just ()
              BS.concat . reverse <$> readIORef sent
            shows' out t = assertBool (show out) (t `BS.isInfixOf` out)
        held <- sentBy (commitOutput (part "one") >> commit [])
        assertBool (show held) (not ("one" `BS.isInfixOf` held))
        joined <- sentBy (traverse_ commitOutput [part "one", part "two", (part "three") {wraps = False}])
        shows' joined "onetwothree"
        released <- sentBy (commitOutput (part "four") >> finishLine >> commitOutput (piece "five"))
        traverse_ (shows' released) ["four", "five"]
        assertBool (show released) (not ("fourfive" `BS.isInfixOf` released)),
      testCase "the start of a line is no reason to wait for a frame" $ do
        gate <- newEmptyMVar
        r <- onHost (\_ -> True <$ readMVar gate) $ \q -> do
          commitOutput (piece "a")
          draw Nothing
          -- Under a line's limit, and with what waits over the output's.
          commitOutput (piece (BS.replicate 4_000_000 0x61))
          commitOutput Piece {vt = BS.replicate 1_000_000 0x62, wraps = True, continues = False}
          liftIO (atomically (writeTBQueue q HostGone))
          told <- withEffToIO SeqUnlift (\run -> timeout 1_000_000 (run (nextEvents True)))
          liftIO (putMVar gate ())
          pure told
        r @?= Just (Just (Events [HostGone])),
      testCase "a line over the limit is broken there only" $ do
        let part n = Piece {vt = BS.replicate n 0x78, wraps = True, continues = True}
            go (out, h) p = let (now', h') = addPiece p h in (out <> map BS.length now', h')
            (printed, left) = foldl' go ([], noLine) (replicate 70 (part 16384))
        (printed, BS.length <$> endLine left) @?= ([lineLimit], Just (6 * 16384)),
      testCase "what fails in drawing is the loop's to throw" $ do
        r <- try . onHost (\_ -> throwIO Overflow) $ \_ -> do
          commitOutput (piece "a")
          draw Nothing
          nextEvents False
        -- The screen itself sees to an 'IOException' (D50).
        r @?= Left Overflow
    ]
  where
    piece vt = Piece {vt, wraps = False, continues = False}

-- | Run on a host whose terminal takes bytes with this action, unless it takes
-- five seconds.
onHost :: (ByteString -> IO Bool) -> (TBQueue Event -> Eff '[Host, IOE] a) -> IO (Maybe a)
onHost send act = do
  screen <- newScreen Display {measure = pure (Just (Size 80 24 0 0)), send, widthMode = Clusters, sync = Synchronized, reflow = Rewraps}
  q <- newTBQueueIO 16
  winched <- newTVarIO False
  timeout 5_000_000 (withHostTty screen q winched (\h -> runEff (runHostTty h (act q))))
