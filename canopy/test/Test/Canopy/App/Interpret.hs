-- | The commands' interpreter by itself (DESIGN.md §11.4): what the host is
-- given to print, and when (§7.3, D53).
module Test.Canopy.App.Interpret (tests) where

import Canopy.App.Command (Command (..))
import Canopy.App.Host (Drawn (..))
import Canopy.App.Interpret (command, withChildScreen)
import Canopy.Session.Block (Piece (..))
import Canopy.Session.Line (addPiece, endLine, lineLimit, noLine)
import Data.ByteString qualified as BS
import Tendril.Render.Doc (doc, text)
import Test.Canopy.App.Support (runShell)
import Test.Canopy.App.Update (testSize)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

tests :: TestTree
tests =
  testGroup
    "Canopy.App.Interpret"
    [ testCase "the start of a line is held until its end" $ do
        held <- drawnBy [CommitOutput (part "one"), CommitDocs []]
        held @?= []
        joined <- drawnBy (map CommitOutput [part "one", part "two", (part "three") {wraps = False}])
        joined @?= [Printed "onetwothree"],
      testCase "the start of a line is printed once nothing will continue it" $ do
        let whole = Piece {vt = "five", wraps = False, continues = False}
            typed = doc [text "typed"]
        other <- drawnBy [CommitOutput (part "four"), CommitOutput whole]
        other @?= [Printed "four", Printed "five"]
        document <- drawnBy [CommitOutput (part "four"), CommitDocs [typed]]
        document @?= [Printed "four", Committed [typed]]
        for_ [MoveWatermark, CommitLoose, CommitBelowPrompt] $ \c -> do
          moved <- drawnBy [CommitOutput (part "four"), c, CommitOutput (part "five") {wraps = False}]
          (c, moved) @?= (c, [Printed "four", Printed "five"]),
      testCase "a line over the limit is broken there only" $ do
        let go (out, h) p = let (now', h') = addPiece p h in (out <> map BS.length now', h')
            (printed, left) = foldl' go ([], noLine) (replicate 70 (part (BS.replicate 16384 0x78)))
        (printed, BS.length <$> endLine left) @?= ([lineLimit], Just (6 * 16384))
    ]
  where
    part vt = Piece {vt, wraps = True, continues = True}
    drawnBy cs = snd <$> runShell testSize [] [] (\t -> withChildScreen t (\_ -> traverse_ (command t) cs))
