-- | Where output is cut (DESIGN.md §7.3): after each mark, and on both sides
-- of what erases the screen, however the output was split into reads.
module Test.Canopy.Session.Frame (tests) where

import Canopy.Session.Frame (Erased (..), Scan, Slice (..), cut, scanStart, sliceLimit)
import Data.ByteString qualified as BS
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

tests :: TestTree
tests =
  testGroup
    "Canopy.Session.Frame"
    [ testCase "a slice ends where a mark does" $
        slices scanStart ["a\ESC]133;A\a> \ESC]133;B\ESC\\b"] @?= ["a\ESC]133;A\a", "> \ESC]133;B\ESC", "\\b"],
      testCase "output with no mark is one slice" $
        slices scanStart ["\ESC[31mred\ESC]0;title\a\ESC\ESC]13\ESC]8;;\ESC\\"] @?= ["\ESC[31mred\ESC]0;title\a\ESC\ESC]13\ESC]8;;\ESC\\"],
      testCase "an escape inside an introducer, or one that ends a mark, may start another" $
        slices scanStart ["\ESC]13\ESC]133;C\ESC]133;D\ax"] @?= ["\ESC]13\ESC]133;C\ESC", "]133;D\a", "x"],
      testCase "what erases the screen is a slice of its own" $ do
        cuts ["a\ESC[H\ESC[2Jb"] @?= [("a\ESC[H", Nothing), ("\ESC[2J", Just Screenful), ("b", Nothing)]
        cuts ["a\ESC[Jb\ESC[0J"] @?= [("a", Nothing), ("\ESC[J", Just BelowCursor), ("b", Nothing), ("\ESC[0J", Just BelowCursor)]
        cuts ["a\ESCcb"] @?= [("a", Nothing), ("\ESCc", Just Screenful), ("b", Nothing)]
        -- The scrollback alone, before which output is captured.
        cuts ["a\ESC[3Jb"] @?= [("a", Nothing), ("\ESC[3J", Nothing), ("b", Nothing)]
        -- What only looks like one.
        cuts ["a\ESC[1Jb\ESC[?1Jc\ESC[2Kd\ESC[22J"] @?= [("a\ESC[1Jb\ESC[?1Jc\ESC[2Kd\ESC[22J", Nothing)],
      testCase "regression 153: a selective erase of the screen is one too" $ do
        let erases = [("\ESC[?J", Just BelowCursor), ("\ESC[?0J", Just BelowCursor), ("\ESC[?2J", Just Screenful), ("\ESC[?3J", Nothing)]
        for_ erases $ \(bs, er) -> cuts ["a" <> bs <> "b"] @?= [("a", Nothing), (bs, er), ("b", Nothing)],
      testCase "what erases the screen is seen when a read splits it" $
        for_ [1 .. 3] $ \n -> do
          let (a, b) = BS.splitAt n "\ESC[2J"
          cuts ["x" <> a, b <> "y"] @?= [("x" <> a, Nothing), (b, Just Screenful), ("y", Nothing)],
      testCase "a slice ends where synchronized output begins" $
        slices scanStart ["a\ESC[?2026hb\ESC[?2026lc"] @?= ["a\ESC[?2026h", "b\ESC[?2026lc"],
      testCase "a slice is no longer than its limit, and a mark across it is whole" $ do
        let long = BS.replicate (sliceLimit - 3) 0x78
        slices scanStart [long <> "\ESC]133;A\a> "] @?= [long <> "\ESC]1", "33;A\a", "> "],
      testCase "the cuts are the same wherever the output is split" $ do
        let out = "a\ESC]133;A\a> \ESC]133;B\ESC\\b\r\n\ESC]133;C\ESC]133;D;0\a\ESC]0;t\a."
            ends = marksEnds . slices scanStart
        for_ [0 .. BS.length out] $ \i ->
          for_ [i .. BS.length out] $ \j -> do
            let (ab, c) = BS.splitAt j out
                (a, b) = BS.splitAt i ab
                parts = filter (not . BS.null) [a, b, c]
            BS.concat (slices scanStart parts) @?= out
            -- The splits themselves are ends too.
            filter (`notElem` [i, j]) (ends parts) @?= filter (`notElem` [i, j]) (ends [out])
    ]
  where
    -- Where each slice ends in the whole output.
    marksEnds = drop 1 . scanl' (\n s -> n + BS.length s) 0

-- | Every slice of the output, given as the reads it came in, and what each
-- erased.
cuts :: [ByteString] -> [(ByteString, Maybe Erased)]
cuts = map (\s -> (s.bytes, s.erased)) . allSlices scanStart

-- | Every slice's bytes.
slices :: Scan -> [ByteString] -> [ByteString]
slices s = map (.bytes) . allSlices s

allSlices :: Scan -> [ByteString] -> [Slice]
allSlices s = \case
  [] -> []
  bs : more
    | BS.null bs -> allSlices s more
    | otherwise -> let (now, rest, s') = cut s bs in now : allSlices s' (rest : more)
