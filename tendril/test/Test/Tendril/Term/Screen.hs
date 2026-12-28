-- | What a driver has on the host's screen (DESIGN.md §5.6, §5.8), drawn on a
-- host that refuses writes and changes size when a test says, and read back
-- as a libghostty terminal shows it.
module Test.Tendril.Term.Screen (tests) where

import Data.ByteString qualified as BS
import Data.Text qualified as T
import Tendril.Render.Doc (Doc, doc)
import Tendril.Render.Doc qualified as Doc
import Tendril.Term.Input (Size (..))
import Tendril.Term.Output (Reflow (..), Sync (..))
import Tendril.Term.Screen
import Tendril.Text.Width (WidthMode (..))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Test.Tendril.Render.Host (host, hostResized)
import Test.Tendril.Render.Host qualified as Host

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
        writeIORef h.size (Size 20 2 0 0)
        draw s (Just tall)
        writeIORef h.size (Size 20 6 0 0)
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
        writeIORef h.size (Size 10 24 0 0)
        overdrawn s
        after <- BS.drop (BS.length before) <$> readIORef h.written
        r <- hostResized Clusters 20 24 before 10 after
        T.lines (T.stripEnd r.text) @?= ["> ab", "cd", "ef", "shell 1", "shell 2", "> ab", "cd", "ef"]
    ]
  where
    line t = doc [Doc.text t] :: Doc

-- | A host the test plays.
data Fake = Fake
  { -- | its size, 20 by 24 at first
    size :: IORef Size,
    -- | whether it refuses what is written
    stopped :: IORef Bool,
    -- | what was written to it
    written :: IORef ByteString
  }

-- | A screen on a host the test plays.
fake :: IO (Screen, Fake)
fake = do
  h <- Fake <$> newIORef (Size 20 24 0 0) <*> newIORef False <*> newIORef ""
  s <-
    newScreen
      Display
        { measure = Just <$> readIORef h.size,
          send = \bs -> do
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
  T.lines . T.stripEnd . (.text) <$> host Clusters 20 24 bs
