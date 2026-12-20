-- | What an interrupt owes a paste it cut short (DESIGN.md §6.2).
module Test.Canopy.Child.Paste (tests) where

import Canopy.Child.Paste (owedAfter)
import Data.ByteString qualified as BS
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

tests :: TestTree
tests =
  testGroup
    "Canopy.Child.Paste"
    [ testCase "a paste cut anywhere is closed by what is owed, its markers whole" $
        for_ [0 .. BS.length paste] $ \n -> do
          let owed
                | n <= 1 = ""
                | n < 7 = BS.drop (n - 1) "\ESC[200~" <> "\ESC[201~"
                | n <= 9 = "\ESC[201~"
                | n < 15 = BS.drop (n - 9) "\ESC[201~"
                | otherwise = ""
          (n, owedAfter "" paste n) @?= (n, owed),
      testCase "a paste stays open over writes, until one closes it" $ do
        owedAfter "\ESC[201~" "more" 4 @?= "\ESC[201~"
        owedAfter "\ESC[201~" "end\ESC[201~" 9 @?= "",
      testCase "a paste that is open does not open again" $
        owedAfter "\ESC[201~" "\ESC[200~x\ESC[201~" 13 @?= "",
      testCase "a second paste in one write is followed" $
        owedAfter "" (paste <> paste) (BS.length paste + 8) @?= "\ESC[201~",
      testCase "a key that begins as a marker does owes nothing" $ do
        owedAfter "" "\ESC" 1 @?= ""
        owedAfter "" "\ESC[2~" 4 @?= ""
    ]
  where
    paste = "a\ESC[200~bc\ESC[201~d"
