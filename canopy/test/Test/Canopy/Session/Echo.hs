-- | Where the echo of an input ends, in what the child writes and in what its
-- terminal shows (DESIGN.md §7.4).
module Test.Canopy.Session.Echo (tests) where

import Canopy.Session.Echo
import Data.ByteString qualified as BS
import Data.Text qualified as T
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

tests :: TestTree
tests =
  testGroup
    "Canopy.Session.Echo"
    [ testCase "it may end where a line does, in any way that one ends" $ do
        stopAt (text ["a"]) "a" @?= Nothing
        stopAt (text ["a"]) "a\r\n1\r\n" @?= Just 3
        stopAt (text ["a"]) "a\ESCE1\n" @?= Just 3
        stopAt (fed "a\ESC" (text ["a"])) "E1" @?= Just 1,
      testCase "a sequence that ends it is found however it is split" $ do
        let end = "\ESC[?1l\ESC>"
            whole = "1 + 1\ESCE" <> end <> "2\r\n"
        for_ [0 .. BS.length whole] $ \n -> do
          let (a, b) = BS.splitAt n whole
              e = expecting (BySequence end) [Expected "1 + 1" "1 + 1"]
              at = stopAt e a <|> (+ n) <$> stopAt (fed a e) b
          at @?= Just (BS.length whole - 3),
      testCase "blanks and line breaks do not count in the text" $ do
        heard "f  (x\r\n, y)" (text ["f (x, y)"]) @?= Whole
        heard "" (text [" "]) @?= Whole
        heard "" (text ["a"]) @?= Unfinished,
      testCase "the next line's echo is looked for at the prompt, or at once if the line discipline's" $ do
        let (line, e) = ended (text ["a", "b"])
        line @?= "a"
        awaited e @?= False
        awaited (atPrompt 1 e) @?= True
        awaited (snd (ended (expecting (ByText True) (map same ["a", "b"])))) @?= True,
      testCase "a line whose echo was not found is passed over at the next prompt" $ do
        let e = atPrompt 1 (muted (text ["a", "b"]))
        heard "b" e @?= Whole
        awaited (atPrompt 0 e) @?= False,
      -- Each was compared with the echo, along with all those before it.
      testCase "regression 188: more blank lines than the echo could have are none of it" $ do
        outgrownBy (T.replicate 10 "\n") (text ["a"]) @?= False
        outgrownBy (T.replicate 100 "\n") (text ["a"]) @?= True
        outgrownBy (T.replicate 100 "\n") (text [T.replicate 100 "\n"]) @?= False,
      testCase "nothing is looked for of a very long input" $
        awaited (text [T.replicate 20000 "a"]) @?= False
    ]
  where
    same t = Expected t t
    text = expecting (ByText False) . map same
