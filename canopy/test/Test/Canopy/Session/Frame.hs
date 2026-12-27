-- | Where output is cut (DESIGN.md §7.3): after each mark, however the
-- output was split into reads.
module Test.Canopy.Session.Frame (tests) where

import Canopy.Session.Frame (Scan, cut, scanStart)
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

-- | Every slice of the output, given as the reads it came in.
slices :: Scan -> [ByteString] -> [ByteString]
slices s = \case
  [] -> []
  bs : more
    | BS.null bs -> slices s more
    | otherwise -> let (now, rest, s') = cut s bs in now : slices s' (rest : more)
