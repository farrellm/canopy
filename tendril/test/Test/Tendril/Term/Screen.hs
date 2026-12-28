-- | What a driver has on the host's screen (DESIGN.md §5.6, §5.8), drawn on a
-- host that refuses writes and changes size when a test says, and read back
-- as a libghostty terminal shows it.
module Test.Tendril.Term.Screen (tests) where

import Control.Exception (IOException, throwIO)
import Data.ByteString qualified as BS
import Foreign.C.Error (Errno, eINTR, eIO, ePIPE, errnoToIOError)
import Tendril.Render.Doc (Doc, doc)
import Tendril.Render.Doc qualified as Doc
import Tendril.Term.Input (Size (..))
import Tendril.Term.Output (Reflow (..), Sync (..))
import Tendril.Term.Screen
import Tendril.Text.Width (WidthMode (..))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Test.Tendril.Render.Host (host, hostResized, screenLines)

tests :: TestTree
tests =
  testGroup
    "Tendril.Term.Screen"
    [ testCase "a commit goes above the live region, and a release in its place" $ do
        (s, h) <- fake
        draw s (Just (line "> ab"))
        commit s [line "one", line "two"]
        shown h >>= (@?= ["one", "two", "> ab"])
        release s [line "> ab"]
        draw s (Just (line "> "))
        shown h >>= (@?= ["one", "two", "> ab", ">"]),
      testCase "what is queued is printed by the next draw, output as it is" $ do
        (s, h) <- fake
        draw s (Just (line "> ab"))
        writeIORef h.written ""
        enqueue s (Document (line "one"))
        enqueue s (Output "\ESC[41mtwo\r\n\r\nthree")
        readIORef h.written >>= (@?= "")
        draw s (Just (line "> "))
        shown h >>= (@?= ["one", "two", "", "three", ">"])
        -- The style it ends in is not the live region's.
        sent <- readIORef h.written
        BS.isInfixOf "three\ESC[0m\ESC]8;;\ESC\\\r\n" sent @?= True,
      testCase "nothing is written for a live region already shown, or for none" $ do
        (s, h) <- fake
        draw s Nothing
        readIORef h.written >>= (@?= "")
        draw s (Just (line "> ab"))
        writeIORef h.written ""
        draw s (Just (line "> ab"))
        readIORef h.written >>= (@?= ""),
      testCase "a new height draws a live region already shown in its window" $ do
        (s, h) <- fake
        let tall = doc [Doc.text "1\n2\n3\n4"]
        writeIORef h.size (Just (Size 20 2 0 0))
        draw s (Just tall)
        writeIORef h.size (Just (Size 20 6 0 0))
        draw s (Just tall)
        shown h >>= (@?= ["1", "2", "3", "4"]),
      -- Regression 135 (DESIGN.md §5.8): a commit whose write was refused,
      -- while the program was stopping, was never printed.
      testCase "regression 135: a commit refused while the program is stopped is printed on the return" $ do
        (s, h) <- fake
        draw s (Just (line "> ab"))
        writeIORef h.stopped True
        commit s [line "one"]
        commit s [line "two"]
        writeIORef h.stopped False
        writeIORef h.written "" -- the shell cleared the screen
        overdrawn s
        shown h >>= (@?= ["one", "two", "> ab"]),
      testCase "regression 135: so is one with no live region" $ do
        (s, h) <- fake
        writeIORef h.stopped True
        commit s [line "one"]
        writeIORef h.stopped False
        overdrawn s
        shown h >>= (@?= ["one"]),
      -- Regression 136 (DESIGN.md §5.6): back from a stop in which the width
      -- changed, the cursor was moved up by the rows of the live region from
      -- before the stop, and the shell's output there was erased.
      testCase "regression 136: a new width after a stop erases nothing of the shell's" $ do
        (s, h) <- fake
        draw s (Just (doc [Doc.text "> ab\ncd\nef"]))
        modifyIORef' h.written (<> "\r\nshell 1\r\nshell 2\r\n")
        before <- readIORef h.written
        writeIORef h.size (Just (Size 10 24 0 0))
        overdrawn s
        after <- BS.drop (BS.length before) <$> readIORef h.written
        r <- hostResized Clusters 20 24 before 10 after
        screenLines r @?= ["> ab", "cd", "ef", "shell 1", "shell 2", "> ab", "cd", "ef"],
      -- Regression 139 (DESIGN.md §5.8): a report older than the measured
      -- size was taken over it until the next draw, erasing the live region.
      testCase "regression 139: a size the host tells does not replace the one it measures" $ do
        (s, h) <- fake
        draw s (Just (line "> ab"))
        writeIORef h.written ""
        resize s (Size 10 5 0 0)
        readIORef h.written >>= (@?= "")
        hostSize s >>= (@?= Size 20 24 0 0),
      testCase "a size the host tells is for what it does not measure" $ do
        (s, h) <- fake
        writeIORef h.size Nothing
        hostSize s >>= (@?= Size 80 24 0 0)
        resize s (Size 100 30 900 600)
        hostSize s >>= (@?= Size 100 30 900 600)
        writeIORef h.size (Just (Size 0 0 0 0))
        hostSize s >>= (@?= Size 100 30 900 600)
        writeIORef h.size (Just (Size 0 40 0 0))
        hostSize s >>= (@?= Size 100 40 0 0),
      -- Regression 140 (DESIGN.md §5.8): a terminal measured in cells alone
      -- lost the pixels the host's report gave for that same size.
      testCase "regression 140: a report's pixels are kept where only the cells are measured" $ do
        (s, h) <- fake
        resize s (Size 20 24 180 480)
        hostSize s >>= (@?= Size 20 24 180 480)
        draw s (Just (line "> ab"))
        hostSize s >>= (@?= Size 20 24 180 480)
        writeIORef h.size (Just (Size 30 24 0 0))
        hostSize s >>= (@?= Size 30 24 0 0),
      -- Regression 141 (DESIGN.md §5.8): documents committed once the
      -- terminal was gone were all kept, and laid out again by each commit.
      testCase "regression 141: a commit to a terminal that is gone is not kept" $
        for_ [eIO, ePIPE] $ \e -> do
          (s, h) <- fake
          draw s (Just (line "> ab"))
          writeIORef h.failing (Just (failure e))
          commit s [line "one"]
          commit s [line "two"]
          writeIORef h.failing Nothing
          writeIORef h.written ""
          commit s [line "three"]
          shown h >>= (@?= ["three", "> ab"]),
      testCase "a commit whose write fails otherwise is printed by the next draw" $ do
        (s, h) <- fake
        draw s (Just (line "> ab"))
        writeIORef h.failing (Just (failure eINTR))
        commit s [line "one"]
        writeIORef h.failing Nothing
        writeIORef h.written ""
        commit s [line "two"]
        shown h >>= (@?= ["one", "two", "> ab"])
    ]
  where
    line t = doc [Doc.text t] :: Doc
    failure :: Errno -> IOException
    failure e = errnoToIOError "write" e Nothing Nothing

-- | A host the test plays.
data Fake = Fake
  { -- | the size it measures, 20 by 24 at first
    size :: IORef (Maybe Size),
    -- | whether it refuses what is written
    stopped :: IORef Bool,
    -- | what a write to it throws, if it fails
    failing :: IORef (Maybe IOException),
    -- | what was written to it
    written :: IORef ByteString
  }

-- | A screen on a host the test plays.
fake :: IO (Screen, Fake)
fake = do
  h <- Fake <$> newIORef (Just (Size 20 24 0 0)) <*> newIORef False <*> newIORef Nothing <*> newIORef ""
  s <-
    newScreen
      Display
        { measure = readIORef h.size,
          send = \bs -> do
            readIORef h.failing >>= traverse_ throwIO
            refused <- readIORef h.stopped
            unless refused (modifyIORef' h.written (<> bs))
            pure (not refused),
          widthMode = Clusters,
          sync = Synchronized,
          reflow = Rewraps
        }
  pure (s, h)

-- | The lines a 20 by 24 host shows.
shown :: Fake -> IO [Text]
shown h = do
  bs <- readIORef h.written
  screenLines <$> host Clusters 20 24 bs
