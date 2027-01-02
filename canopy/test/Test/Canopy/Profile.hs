-- | Choosing a profile from a command or a project (DESIGN.md §7.1).
module Test.Canopy.Profile (tests) where

import Canopy.Child.Model (Launch (arguments, sideChannel))
import Canopy.Profile
import Canopy.Profile.Builtin (builtins, generic)
import Canopy.Profile.Builtin qualified as Builtin
import Canopy.Session.Block (BlockStatus (..))
import Canopy.Session.Submit (Sending (..), sending)
import Test.Canopy.Child.Pty (child)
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
        project [["src"], [".cabal", ".bashrc"]] @?= Nothing
        project [[".cabal", "x.cabal"]] @?= Just ghci.name,
      testCase "the nearest directory decides, then the first profile" $ do
        project [["src"], ["x.cabal"], ["pyproject.toml"]] @?= Just ghci.name
        project [["x.cabal", "pyproject.toml"]] @?= Just python.name,
      testCase "a profile with no command of its own is not a project's" $
        fmap ((.name) . fst) (forProject [python {command = Nothing}, ghci] [["pyproject.toml"], ["x.cabal"]]) @?= Just ghci.name,
      testCase "the built-in profiles are found by their programs and projects" $ do
        let chosen = fmap (.name) . forCommand builtins
        map chosen ["python3.14", "ghci", "cabal", "bash"] @?= map (fmap ProfileName) [Just "python", Just "ghci", Just "ghci", Nothing]
        fmap snd (forProject builtins [["pyproject.toml"]]) @?= Just ("python3", [])
        fmap snd (forProject builtins [["cabal.project"]]) @?= Just ("cabal", ["repl"]),
      testCase "a command that starts no REPL is not a profile's" $ do
        let starts p prog as = isJust (p.launch (child prog as))
        map (starts Builtin.ghci "cabal") [["repl", "x"], ["-v0", "repl"], ["build"], ["run", "repl"], []] @?= [True, True, False, False, False]
        map (starts Builtin.ghci "ghc") [["--interactive"], ["A.hs"]] @?= [True, False]
        starts Builtin.ghci "stack" ["ghci"] @?= True
        starts Builtin.ghci "ghci" ["A.hs"] @?= True
        map (starts Builtin.python "python3") [[], ["-q"], ["a.py"], ["-i", "a.py"], ["-m", "pdb"], ["-X"]] @?= [True, True, False, True, False, False]
        starts Builtin.python "python2.7" [] @?= False,
      testCase "python keeps its options before the bootstrap, and its script after" $ do
        let l = Builtin.python.launch (child "python3" ["-qi", "-Wi", "a.py", "-i"])
        fmap (.sideChannel) l @?= Just True
        fmap (\x -> (take 3 x.arguments, drop 4 x.arguments)) l @?= Just (["-q", "-Wi", "-c"], ["a.py", "-i"]),
      testCase "ghci's prompts are not to be set, and its other options are" $
        map (isJust . Builtin.ghci.refuse) [":set prompt \"x\"", "  :se  prompt-cont x", "1\n:set prompt-function f", ":set -Wall", ":s prompt x", "set prompt"]
          @?= [True, True, True, False, False, False],
      testCase "regression 197: nor are ghci's prompts to be unset" $
        map (isJust . Builtin.ghci.refuse) [":unset prompt", ":uns +t prompt-cont", ":unset +t", ":undef prompt"] @?= [True, True, False, False],
      testCase "ghci's output says whether its input failed" $
        map (\out -> ($ out) <$> Builtin.ghci.recognise) ["*** Exception: divide by zero", "<interactive>:1:1: error: [GHC-88464]", "<no location info>: error: x", "an error: x", "1"]
          @?= map Just [Failed, Failed, Failed, Succeeded, Succeeded],
      testCase "ghci is sent several lines between its brackets, commands as they are, and no tab" $ do
        let sent = fst . sending Builtin.ghci.submit False False
        sent "f x\n\t| x = 1\na\tb" @?= [Typed ":{\rf x\r        | x = 1\ra       b\r:}\r"]
        sent ":t f\n:t g" @?= [Typed ":t f\r:t g\r"]
        sent ":{\nf\n:}" @?= [Typed ":{\rf\r:}\r"]
        sent "f" @?= [Typed "f\r"],
      testCase "regression 192: ghci's brackets are not put around others, nor around the commands before an input" $ do
        let sent = fst . sending Builtin.ghci.submit False False
        sent ":set -Wall\n:{\nf\n:}" @?= [Typed ":set -Wall\r:{\rf\r:}\r"]
        sent ":set -Wall\nf = 1\ng = f" @?= [Typed ":set -Wall\r:{\rf = 1\rg = f\r:}\r"]
        sent ":set -Wall\nf" @?= [Typed ":set -Wall\rf\r"]
        sent "x = 1\n  :| []" @?= [Typed ":{\rx = 1\r  :| []\r:}\r"],
      testCase "regression 193: ghci is not set up when it only evaluates an expression or says its version" $
        map (isJust . Builtin.ghci.launch . child "ghci") [["-e", "main"], ["--version"], ["-Wall", "A.hs"]] @?= [False, False, True]
    ]
  where
    project = fmap ((.name) . fst) . forProject [python, ghci]
    python = generic {name = ProfileName "python", detect = [RunsProgram "python", HasFile "pyproject.toml"], command = Just ("python3", [])}
    ghci = generic {name = ProfileName "ghci", detect = [RunsProgram "ghci", HasFile "*.cabal"], command = Just ("cabal", ["repl"])}
