-- | M0 smoke tests: the package builds, links and is wired (DESIGN.md §13);
-- and the command line (M3.4).
module Test.Canopy (tests) where

import Canopy (components)
import Canopy.Cli (Action (..), parseArgs)
import Data.List (lookup)
import Effectful (runEff)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

tests :: TestTree
tests =
  testGroup
    "canopy"
    [ testCase "every component reports a version" $ do
        cs <- runEff components
        map fst cs @?= ["canopy", "tendril", "tree-sitter ABI", "libghostty-vt"]
        lookup "tree-sitter ABI" cs @?= Just "13..15",
      testCase "the command line names the program and its arguments" $ do
        parseArgs ["python3", "-q"] @?= Run "python3" ["-q"]
        parseArgs ["--", "--version"] @?= Run "--version" []
        parseArgs ["--version"] @?= Version
        parseArgs ["-x"] @?= Usage
        parseArgs [] @?= RunProject
    ]
