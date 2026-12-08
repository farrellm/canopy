-- | @tendril-demo@'s command line, validator and history directory
-- ("Tendril.Demo", DESIGN.md §5.1).
module Test.Tendril.Demo (tests) where

import System.Directory (getTemporaryDirectory, removeFile)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (hClose, openTempFile)
import Tendril.Demo (Options (..), brackets, parse, prepareHistory, usage)
import Tendril.Editor (Indent (..), Validity (..))
import Tendril.Text.Buffer (fromText)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

tests :: TestTree
tests =
  testGroup
    "Tendril.Demo"
    [ testCase "an open bracket continues the input, two columns a bracket" $ do
        valid "f(x, [y" @?= Incomplete (Indent "    ")
        valid "f(x)" @?= Complete
        valid "a \\" @?= Incomplete (Indent ""),
      -- Regression 82 (§5.1): the count was clamped at zero only at the
      -- end, so a closing bracket with no opening one closed one opened
      -- after it, and Enter submitted an input whose last bracket was open.
      testCase "regression 82: a closing bracket with nothing open closes nothing opened after it" $ do
        valid ") (" @?= Incomplete (Indent "  ")
        valid "x) (y" @?= Incomplete (Indent "  ")
        valid "]]" @?= Complete,
      -- Regression 87 (§5.1): brackets in a string or a character literal
      -- were counted, so Enter on print("(") went on to a new line.
      testCase "regression 87: brackets in a string or a character literal are not counted" $ do
        valid "print(\"(\")" @?= Complete
        valid "f(\"a \\\" ( b\"" @?= Incomplete (Indent "  ")
        valid "elem '(' xs && x == '\\''" @?= Complete
        valid "f' (x" @?= Incomplete (Indent "  ")
        -- A string left open ends at its line's end.
        valid "s = \"(\nf(" @?= Incomplete (Indent "  "),
      -- Regression 83 (§5.1): a history directory that could not be made
      -- threw before the first prompt, though a history that cannot be
      -- saved is kept in memory and ends nothing.
      testCase "regression 83: a history directory that cannot be made does not throw" $ do
        dir <- getTemporaryDirectory
        (file, h) <- openTempFile dir "tendril-demo"
        hClose h
        -- A directory under a plain file cannot be made.
        prepareHistory (file </> "state" </> "history")
        removeFile file,
      testCase "the command line sets the history and the timer" $ do
        parse defaults ["--no-history", "--tick", "2"] @?= Right Options {historyPath = Nothing, tick = Just 2}
        parse defaults ["--history", "h"] @?= Right defaults {historyPath = Just "h"}
        parse defaults ["--tick", "0"] @?= Left (ExitFailure 2, usage)
        parse defaults ["--bogus"] @?= Left (ExitFailure 2, usage),
      -- Regression 84 (§5.1): a --tick whose microseconds overflowed an Int
      -- was taken, and the timer waited a wrapped, tiny delay between lines.
      testCase "regression 84: a --tick whose microseconds overflow is refused" $ do
        let most = maxBound `div` 1_000_000 :: Int
        parse defaults ["--tick", show most] @?= Right defaults {tick = Just most}
        parse defaults ["--tick", show (most + 1)] @?= Left (ExitFailure 2, usage),
      -- Regression 85 (§5.1): --help and --version were answered only as
      -- the last argument; anywhere else they were refused with exit 2.
      testCase "regression 85: --help and --version are answered wherever they come" $ do
        parse defaults ["--help", "--no-history"] @?= Left (ExitSuccess, usage)
        parse defaults ["--tick", "1", "--help"] @?= Left (ExitSuccess, usage)
        first fst (parse defaults ["--version", "--tick", "1"]) @?= Left ExitSuccess
    ]
  where
    valid = brackets . fromText
    defaults = Options {historyPath = Just "history", tick = Nothing}
