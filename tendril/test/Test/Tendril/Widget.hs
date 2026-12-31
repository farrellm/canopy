-- | T3's widgets, drawn by the renderer (PLAN.md M2.12, DESIGN.md §5.6,
-- §5.8): screen goldens, one or more per widget.
--
-- Each golden is an editor driven by keys and answers through 'step', drawn
-- by 'view', laid out and painted by tendril, and fed to a fresh libghostty
-- terminal ("Test.Tendril.Render.Host"), in
-- @test/golden/widget/<name>.screen@. Goldens are read before they are
-- accepted (@--accept@), and the commit says why the output is right (§11.1).
module Test.Tendril.Widget (tests) where

import Data.Text qualified as T
import Tendril.Editor
  ( Answer (..),
    Candidate (..),
    CompletionList (..),
    Diag (..),
    EditorInput (..),
    EditorState,
    Hint (..),
    Plugins (..),
    Request (..),
    Revision,
    Span (..),
    Validity (..),
    defaultPlugins,
    editor,
    millis,
    step,
  )
import Tendril.Editor.View (Theme (..), defaultTheme, inputLines, view, viewMasked)
import Tendril.Keymap (Key (..), key, withShift)
import Tendril.Keymap.Emacs (emacs)
import Tendril.Render.Doc (Doc (..), Inline (..), Line (..), text)
import Tendril.Render.Layout (layout)
import Tendril.Render.Style (Color (..), Style (..), plain)
import Tendril.Term.Output (paint)
import Tendril.Text.Units (offset, range)
import Tendril.Text.Width (WidthMode (..))
import Tendril.Widget.Prompt (Prompt (..), promptLines, textPrompt)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Golden (goldenVsString)
import Test.Tasty.HUnit (testCase, (@?=))
import Test.Tendril.Editor (c, chordI, key', searched, typing)
import Test.Tendril.Editor qualified as Editor
import Test.Tendril.Render.Host (dump, host)

tests :: TestTree
tests =
  testGroup
    "Tendril.Widget"
    [ testGroup "goldens" (map golden goldens),
      testGroup "input" inputCases,
      testGroup "masked" maskedCases
    ]

-- * Goldens

-- | A golden: its name, the host's width mode, columns and rows, the
-- plug-ins and theme, and the editor drawn.
data Golden = Golden String WidthMode Word16 Word16 Plugins Theme Ed

golden :: Golden -> TestTree
golden (Golden name mode cols rows p th s) =
  goldenVsString name ("test/golden/widget/" <> name <> ".screen") $
    dump <$> host mode cols rows (paint (layout mode (offset (fromIntegral cols)) (view mode p th s)))

goldens :: [Golden]
goldens =
  [ -- The prompt, a multi-line input after it in the highlighter's
    -- styles, each later line after blanks as wide as the prompt, and the
    -- cursor inside the second line.
    Golden "prompt" Clusters 24 4 highlighting defaultTheme $
      drive (typing "def f(x):" <> [c 'j'] <> typing "  return x" <> [c 'b', c 'b']),
    -- A continuation prompt of its own, after a prompt with a wide
    -- character in it.
    Golden "prompt-continuation" Clusters 24 4 defaultPlugins defaultTheme {prompt = Prompt (Line [Run plain {foreground = Palette 2} "\x5BBD> "]) (Just (text "... "))} $
      drive (typing "a" <> [c 'j'] <> typing "b"),
    -- The hint after the end of the input, with the cursor there, greyed.
    Golden "hint" Clusters 24 3 defaultPlugins defaultTheme $
      answered (typing "pr") (\r -> Hinted r (Just (Hint "int(\"hello\")"))),
    -- Regression 57: the hint after the input's end with the cursor moved
    -- back into it, as fish keeps its suggestion.
    Golden "hint-cursor-back" Clusters 24 3 defaultPlugins defaultTheme $
      fst (run [c 'b', c 'b'] (answered (typing "pr") (\r -> Hinted r (Just (Hint "int(\"hello\")"))))),
    -- The completion menu below the cursor, its details in a column of
    -- their own, the second candidate chosen.
    Golden "menu" Clusters 30 8 defaultPlugins defaultTheme $
      let s = answered (typing "x = pr" <> [key' Tab]) (\r -> Completed r (CompletionList (range (offset 4) (offset 6)) [Candidate "print" (Just "function"), Candidate "property" (Just "class"), Candidate "pr" Nothing]))
       in fst (run [key' Tab] s),
    -- A list longer than the menu, shown a page at a time: the second page,
    -- the candidate before the first chosen, and the menu moved left to fit.
    Golden "menu-page" Clusters 14 12 defaultPlugins defaultTheme $
      let s = answered (typing "      v" <> [key' Tab]) (\r -> Completed r (CompletionList (range (offset 6) (offset 7)) [Candidate ("value_" <> show i) Nothing | i <- [1 :: Int .. 10]]))
       in fst (run [chordI (withShift (key Tab))] s),
    -- The selection in inverse video, the diagnostic's range underlined,
    -- and its message below the input.
    Golden "diagnostic" Clusters 24 4 invalid defaultTheme $
      driveWith invalid (typing "f(1, 2" <> [key' Enter, c 'a', c ' ', c 'f', c 'f']),
    -- The history search: the match shown in the input's place, the text
    -- searched for marked in it and the cursor at its start, and the
    -- search's line below.
    Golden "search" Clusters 30 4 defaultPlugins defaultTheme $
      searched "dr" "an" ["xs = range(10)", "print(answer)"],
    -- A search with no match: the input as it was, and the search failing.
    Golden "search-failing" Clusters 30 4 defaultPlugins defaultTheme $
      searched "dr" "zz" []
  ]

-- | Keywords in bold blue.
highlighting :: Plugins
highlighting =
  defaultPlugins
    { highlight = \_ b ->
        let t = toText b
         in [ Span (range (offset (fromIntegral i)) (offset (fromIntegral (i + T.length w)))) plain {bold = True, foreground = Palette 4}
            | w <- ["def", "return"],
              (before, rest) <- T.breakOnAll w t,
              not (T.null rest),
              let i = T.length before
            ]
    }

-- | A validator for which an input is invalid at its first bracket.
invalid :: Plugins
invalid = defaultPlugins {validate = \_ b -> Invalid (Diag (Just (range (offset 1) (offset (fromIntegral (T.length (toText b)))))) "'(' was never closed")}

-- | The editor's state after keys, and an answer for the revision they
-- leave.
answered :: [EditorInput] -> (Revision -> Answer) -> Ed
answered is a = let s = drive is in fst (step defaultPlugins (millis 0) (Answer (a s.revision)) s)

-- * A masked input

maskedCases :: [TestTree]
maskedCases =
  [ testCase "a star for each character, on its own lines, with the cursor" $
      masked (drive (typing "ab" <> [c 'j'] <> typing "c" <> [c 'b']))
        @?= ["> **", "  |*"],
    testCase "nothing that is made from the text is drawn" $ do
      let s = driveWith invalid (typing "f(1, 2" <> [key' Enter, c 'a', c ' ', c 'f'])
      masked s @?= ["> *|*****"]
      masked (answered (typing "pr") (\r -> Hinted r (Just (Hint "int")))) @?= ["> **|"],
    testCase "a search shows its match, and the stars while it has none" $ do
      masked (searched "dr" "an" ["print(answer)"]) @?= ["> print(|answer)", "history search: an"]
      masked (searched "dr" "zz" []) @?= ["> **|", "failing history search: zz"]
  ]
  where
    masked s = map drawn (viewMasked Clusters defaultTheme s).lines
    drawn l = mconcat (map (\case Run _ t -> t; Cursor -> "|") l.inlines)

-- * The input's lines

inputCases :: [TestTree]
inputCases =
  [ testCase "spans give styles, plain between and after them, and the cursor is marked" $
      inputLines "abcd" [Span (range (offset 1) (offset 2)) bold] [] (offset 3) []
        @?= [Line [Run plain "a", Run bold "b", Run plain "c", Cursor, Run plain "d"]],
    testCase "an overlay changes what it covers, over the spans" $
      inputLines "abcd" [Span (range (offset 0) (offset 2)) bold] [(range (offset 1) (offset 3), \st -> st {inverse = True})] (offset 4) []
        @?= [Line [Run bold "a", Run bold {inverse = True} "b", Run plain {inverse = True} "c", Run plain "d", Cursor]],
    testCase "a span out of order or past the end is cut to what is left" $
      inputLines "abc" [Span (range (offset 1) (offset 9)) bold, Span (range (offset 0) (offset 2)) bold] [] (offset 0) []
        @?= [Line [Cursor, Run plain "a", Run bold "bc"]],
    testCase "a line feed breaks the line, and what comes after the cursor at the end follows it" $
      inputLines "a\n" [] [] (offset 2) [Run plain "h"]
        @?= [Line [Run plain "a"], Line [Cursor, Run plain "h"]],
    testCase "an empty input is the cursor" $
      inputLines "" [] [] (offset 0) [] @?= [Line [Cursor]],
    testCase "a prompt of a text in a style" $
      textPrompt bold "> " @?= Prompt (Line [Run bold "> "]) Nothing,
    testCase "regression 58: a tab in the prompt widens the continuation's blanks to its stop" $
      [mconcat [t | Run _ t <- l.inlines] | l <- promptLines Clusters (Prompt (Line [Run bold "a\t", Run plain "\t> "]) Nothing) [text "x", text "y"]]
        @?= ["a       " <> "        > x", T.replicate 18 " " <> "y"],
    testCase "regression 66: a prompt of two lines continues as wide as its last, its tabs from the first column" $ do
      let texts p = [mconcat [t | Run _ t <- l.inlines] | l <- promptLines Clusters (textPrompt plain p) [text "x", text "y"]]
      texts "in [1]\n> " @?= ["in [1]\n> x", "  y"]
      texts "in [1]\n\t" @?= ["in [1]\n" <> T.replicate 8 " " <> "x", T.replicate 8 " " <> "y"]
  ]
  where
    bold = plain {bold = True}

-- * Driving the editor

type Ed = EditorState ()

drive :: [EditorInput] -> Ed
drive = driveWith defaultPlugins

driveWith :: Plugins -> [EditorInput] -> Ed
driveWith p is = fst (runWith p is (editor emacs))

run :: [EditorInput] -> Ed -> (Ed, [Request ()])
run = runWith defaultPlugins

runWith :: Plugins -> [EditorInput] -> Ed -> (Ed, [Request ()])
runWith = Editor.run
