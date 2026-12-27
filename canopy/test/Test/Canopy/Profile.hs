-- | Choosing a profile from a command or a project (DESIGN.md §7.1).
module Test.Canopy.Profile (tests) where

import Canopy.Profile
import Canopy.Profile.Builtin (generic)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

tests :: TestTree
tests =
  testGroup
    "Canopy.Profile"
    [ testCase "a program selects its profile, by its file name and with any version" $ do
        let chosen = fmap (.name) . forCommand [python, ghci]
        map chosen ["python", "/usr/bin/python3", "./python3.14", "ghci-9.12.4"]
          @?= [Just python.name, Just python.name, Just python.name, Just ghci.name]
        map chosen ["pythonista", "ghc", "py", "python/run", "python3-config"] @?= replicate 5 Nothing,
      testCase "a project selects a profile, by a file's name or ending" $ do
        let chosen = fmap (first (.name)) . forProject [python, ghci]
        chosen [["README.md", "canopy.cabal"]] @?= Just (ghci.name, ("cabal", ["repl"]))
        chosen [["pyproject.toml"]] @?= Just (python.name, ("python3", []))
        chosen [["cabal", "my-pyproject.toml"], []] @?= Nothing,
      testCase "regression 121: a home directory with a .cabal in it is not a cabal project" $ do
        let chosen = fmap ((.name) . fst) . forProject [python, ghci]
        chosen [["src"], [".cabal", ".bashrc"]] @?= Nothing
        chosen [[".cabal", "x.cabal"]] @?= Just ghci.name,
      testCase "the nearest directory decides, then the first profile" $ do
        let chosen = fmap ((.name) . fst) . forProject [python, ghci]
        chosen [["src"], ["x.cabal"], ["pyproject.toml"]] @?= Just ghci.name
        chosen [["x.cabal", "pyproject.toml"]] @?= Just python.name,
      testCase "a profile with no command of its own is not a project's" $
        fmap ((.name) . fst) (forProject [python {command = Nothing}, ghci] [["pyproject.toml"], ["x.cabal"]]) @?= Just ghci.name
    ]
  where
    python = generic {name = ProfileName "python", detect = [RunsProgram "python", HasFile "pyproject.toml"], command = Just ("python3", [])}
    ghci = generic {name = ProfileName "ghci", detect = [RunsProgram "ghci", HasFile "*.cabal"], command = Just ("cabal", ["repl"])}
