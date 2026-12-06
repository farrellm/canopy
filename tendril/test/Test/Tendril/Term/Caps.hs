-- | "Tendril.Term.Caps": what the replies to the startup queries say, and
-- the modes turned on from them (DESIGN.md §5.7).
module Test.Tendril.Term.Caps (tests) where

import Data.Map.Strict qualified as Map
import Tendril.Term.Caps
import Tendril.Term.Input (InputEvent (..), ModeFamily (..), ModeSetting (..), TerminalReply (..), decode, decoder)
import Tendril.Term.Output (Sync (..))
import Tendril.Text.Width (WidthMode (..))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

tests :: TestTree
tests =
  testGroup
    "Tendril.Term.Caps"
    [ testCase "the decoder reads a reply to each query" $ do
        -- What a kitty-protocol terminal with 2026 set, 2027 reset and
        -- 2004 off answers, in order.
        let bytes = "\ESC[?0u\ESC[?2026;2$y\ESC[?2027;2$y\ESC[?2048;2$y\ESC[?2004;2$y\ESC[?62;22c"
            (es, _) = decode bytes decoder
            caps = foldl' (\c -> \case Reply r -> heard r c; _ -> c) unknown es
        complete caps @?= True
        caps.kittyFlags @?= Just 0
        Map.toList caps.decModes @?= [(2004, Reset), (2026, Reset), (2027, Reset), (2048, Reset)],
      testCase "a host that answers everything" $ do
        let caps = answers [KittyKeyboardFlags 0, mode 2026 Reset, mode 2027 Reset, mode 2048 Reset, mode 2004 Reset, da1]
        kittyKeyboard caps @?= True
        sync caps @?= Synchronized
        widthMode caps @?= Clusters
        inBandResize caps @?= True
        modes caps
          @?= Modes
            { on = "\ESC[>5u\ESC[?2027h\ESC[?2048h\ESC[?2004h",
              off = "\ESC[?2004l\ESC[?2048l\ESC[?2027l\ESC[<u"
            },
      testCase "a host that answers only DA1 has none of it, but bracketed paste" $ do
        let caps = answers [da1]
        complete caps @?= True
        kittyKeyboard caps @?= False
        sync caps @?= Unsynchronized
        widthMode caps @?= CodePoints
        inBandResize caps @?= False
        modes caps @?= Modes {on = "\ESC[?2004h", off = "\ESC[?2004l"},
      testCase "a mode already set is left set" $ do
        let caps = answers [mode 2027 Set, mode 2048 Set, mode 2004 Set, da1]
        widthMode caps @?= Clusters
        inBandResize caps @?= True
        modes caps @?= mempty,
      testCase "a mode the host does not know is not turned on" $ do
        let caps = answers [mode 2026 NotRecognized, mode 2027 PermanentlyReset, mode 2004 NotRecognized, da1]
        sync caps @?= Unsynchronized
        widthMode caps @?= CodePoints
        modes caps @?= mempty,
      testCase "nothing is heard after DA1, and nothing not asked for" $ do
        let caps = answers [mode 1000 Set, da1, KittyKeyboardFlags 1, mode 2026 Set]
        caps @?= unknown {primary = Just [62, 22]}
    ]
  where
    answers = foldl' (flip heard) unknown
    mode = ModeReport DecMode
    da1 = PrimaryAttributes [62, 22]
