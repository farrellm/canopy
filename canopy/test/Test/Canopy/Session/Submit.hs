-- | What each submission style sends (DESIGN.md §7.5), and which lines the
-- child reads of it.
module Test.Canopy.Session.Submit (tests) where

import Canopy.Session.Submit (Sending (..), SubmitStyle (..), sending)
import Data.Text qualified as T
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

tests :: TestTree
tests =
  testGroup
    "Canopy.Session.Submit"
    [ testCase "lines are ended by Enter, with a paste taken or not" $ do
        sending Lines True False "a\nb" @?= ([Typed "a\rb\r"], ["a", "b"])
        sending Lines False False "" @?= ([Typed "\r"], [""]),
      testCase "a paste is one line, where the child takes one" $ do
        sending Bracketed True False "a\nb" @?= ([Pasted "a\nb"], ["a\nb"])
        sending Bracketed True False "" @?= ([Typed "\r"], [""])
        sending Bracketed False False "a\nb" @?= ([Typed "a\rb\r"], ["a", "b"]),
      testCase "several lines are wrapped, and one is not, nor more of an input" $ do
        let style = Wrapped ":{" ":}"
        sending style False False "a\nb" @?= ([Typed ":{\ra\rb\r:}\r"], [":{", "a", "b", ":}"])
        sending style False False "a" @?= ([Typed "a\r"], ["a"])
        sending style False True "a\nb" @?= ([Typed "a\rb\r"], ["a", "b"]),
      testCase "a blank line ends several, unless they end in one" $ do
        sending BlankLineTerminated False False "if x:\n  y" @?= ([Typed "if x:\r  y\r\r"], ["if x:", "  y", ""])
        sending BlankLineTerminated False False "if x:\n  y\n" @?= ([Typed "if x:\r  y\r\r"], ["if x:", "  y", ""])
        sending BlankLineTerminated False False "x" @?= ([Typed "x\r"], ["x"])
        sending BlankLineTerminated False True "a\nb" @?= ([Typed "a\rb\r"], ["a", "b"]),
      testCase "a style that a profile chooses by the input, and a frame" $ do
        let style = Custom (\t -> (if ":" `T.isPrefixOf` t then Lines else Bracketed, t <> "!"))
        sending style True False ":a\nb" @?= ([Typed ":a\rb!\r"], [":a", "b!"])
        sending style True False "a\nb" @?= ([Pasted "a\nb!"], ["a\nb!"])
        sending Channel True False "a\nb" @?= ([Framed "a\nb"], ["a\nb"])
    ]
