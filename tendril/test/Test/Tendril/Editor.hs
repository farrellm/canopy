-- | The editor (DESIGN.md §5.5, §5.8, §11.4): 'step' tested as a pure
-- function, with no thread. An answer for an old revision is dropped; after a
-- 'NotReady', later input is held and replayed in order when 'Validated'
-- arrives; and the editor's own keys and commands.
module Test.Tendril.Editor (tests, run, searched, key', chordI, c, typing) where

import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Tendril.Edit.Command (Command (..))
import Tendril.Edit.Selection (Selection (..))
import Tendril.Editor
  ( Answer (..),
    Candidate (..),
    CompletionList (..),
    Diag (..),
    EditorInput (..),
    EditorState,
    Hint (..),
    HistoryEntry (..),
    HistoryQuery (..),
    Indent (..),
    Plugins (..),
    Request (..),
    Revision,
    Validity (..),
    defaultPlugins,
    discardSince,
    editor,
    historyPage,
    millis,
    step,
  )
import Tendril.Keymap (Key (..), KeyChord, ModifierKey (..), bind, key, withAlt, withCtrl, withShift)
import Tendril.Keymap.Emacs (emacs)
import Tendril.Term.Input (InputEvent (..), keyEvent)
import Tendril.Text.Units (offset, range)
import Tendril.Widget.Search (failing, showing)
import Test.QuickCheck (Gen, chooseInt, conjoin, counterexample, cover, elements, forAll, frequency, listOf, vectorOf, (===))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))
import Test.Tasty.QuickCheck (testProperty)

tests :: TestTree
tests =
  testGroup
    "Tendril.Editor"
    [ testCase "typing inserts, and a bound key runs its command" $
        text (fst (run defaultPlugins (typing "abc" <> [c 'a'] <> typing "x") start)) @?= "xabc",
      testCase "typing asks for a hint for each new text" $ do
        let (s, rs) = run defaultPlugins (typing "a") start
        rs @?= [WantHint s.revision "a"],
      testCase "a hint for an old revision is dropped" $ do
        let s1 = fst (run defaultPlugins (typing "a") start)
            s2 = fst (run defaultPlugins (typing "b") s1)
            hinted r = (fst (step defaultPlugins (millis 0) (Answer (Hinted r (Just (Hint "c")))) s2)).hint
        hinted s1.revision @?= Nothing
        hinted s2.revision @?= Just (Hint "c"),
      testCase "regression 57: a hint is for the text, kept as the cursor moves, and taken only from the end" $ do
        let (s1, rs1) = run defaultPlugins (typing "ab" <> [c 'b'] <> typing "x") start
        (text s1, [b | WantHint _ b <- rs1]) @?= ("axb", ["a", "ab", "axb"])
        let s2 = fst (step defaultPlugins (millis 0) (Answer (Hinted s1.revision (Just (Hint "c")))) s1)
            s3 = fst (run defaultPlugins [c 'b', c 'f'] s2)
        (text s3, s3.hint) @?= ("axb", Just (Hint "c"))
        text (fst (run defaultPlugins [c 'e', c 'f'] s3)) @?= "axbc",
      testCase "a hint is cleared when the text changes" $ do
        let s1 = fst (run defaultPlugins (typing "a") start)
            s2 = fst (step defaultPlugins (millis 0) (Answer (Hinted s1.revision (Just (Hint "b")))) s1)
        (fst (run defaultPlugins (typing "x") s2)).hint @?= Nothing,
      testCase "after NotReady, input is held, and replayed in order when Validated arrives" $ do
        let p = defaultPlugins {validate = \_ _ -> NotReady}
            (s1, rs1) = run p (typing "x" <> [key' Enter]) start
            r = s1.revision
            (s2, rs2) = run p (typing "yz") s1
        assertBool "asks for the validity" (WantValidity r "x" `elem` rs1)
        (s1.holding, s2.holding, text s2, rs2) @?= (True, True, "x", [])
        let (s3, rs3) = step p (millis 0) (Answer (Validated r Complete)) s2
        (s3.holding, text s3) @?= (False, "yz")
        take 2 rs3 @?= [Record (HistoryEntry "x"), Submit "x"]
        let (s4, _) = step p (millis 0) (Answer (Validated r (Incomplete (Indent "  ")))) s2
        text s4 @?= "x\n  yz",
      testCase "a Validated for another revision does not end the hold" $ do
        let p = defaultPlugins {validate = \_ _ -> NotReady}
            s0 = fst (run p (typing "w") start)
            s1 = fst (run p (typing "x" <> [key' Enter]) s0)
            s2 = fst (step p (millis 0) (Answer (Validated s0.revision Complete)) s1)
        (s2.holding, text s2) @?= (True, "wx"),
      testCase "C-c is not held: it ends the hold, drops what was held, and interrupts" $ do
        let p = defaultPlugins {validate = \_ _ -> NotReady}
            s1 = fst (run p (typing "x" <> [key' Enter] <> typing "y") start)
            r = s1.revision
            (s2, rs2) = run p [c 'c'] s1
        (s1.holding, s2.holding, text s2, rs2) @?= (True, False, "", [Interrupt])
        -- The late answer is for the old revision, so nothing is submitted.
        let (s3, rs3) = step p (millis 0) (Answer (Validated r Complete)) s2
        (text s3, filter isSubmit rs3) @?= ("", []),
      testCase "a validator that never says NotReady never holds" $ do
        let (s, rs) = run defaultPlugins (typing "x" <> [key' Enter] <> typing "y") start
        (s.holding, text s) @?= (False, "y")
        assertBool "submits" (Submit "x" `elem` rs),
      testCase "an incomplete input gets a new line with its indentation" $
        text (fst (run defaultPlugins {validate = \_ _ -> Incomplete (Indent "    ")} (typing "if" <> [key' Enter]) start)) @?= "if\n    ",
      testCase "an invalid input is kept, with its reason, until it changes" $ do
        let d = Diag Nothing "no"
            p = defaultPlugins {validate = \_ _ -> Invalid d}
            (s1, rs1) = run p (typing ")" <> [key' Enter]) start
        (text s1, s1.diagnostic, filter isSubmit rs1) @?= (")", Just d, [])
        (fst (run p (typing "x") s1)).diagnostic @?= Nothing,
      testCase "a blank input is submitted but not recorded" $ do
        let (_, rs) = run defaultPlugins (typing " " <> [key' Enter]) start
        filter (\case Record _ -> True; Submit _ -> True; _ -> False) rs @?= [Submit " "],
      testCase "C-d ends an empty input, and deletes on in one that is not" $ do
        snd (run defaultPlugins [c 'd'] start) @?= [EndInput]
        text (fst (run defaultPlugins (typing "ab" <> [c 'a', c 'd']) start)) @?= "b"
        snd (run defaultPlugins [key' DeleteKey] start) @?= [],
      testCase "a run of C-d is one step to undo, as Delete NextCluster's is" $
        text (fst (run defaultPlugins (typing "abc" <> [c 'a', c 'd', c 'd', c '_']) start)) @?= "abc",
      testCase "C-c while a register is named interrupts, and C-q quotes it" $ do
        let (s, rs) = run defaultPlugins (typing "ab" <> [c 'x', key' (Char 'r'), key' (Char 'i'), c 'c']) start
        (text s, viaNonEmpty last rs, s.pending) @?= ("", Just Interrupt, False)
        text (fst (run defaultPlugins [c 'q', c 'c'] start)) @?= "\ETX",
      testCase "the external editor's line breaks are line feeds" $ do
        let (s1, rs1) = run defaultPlugins (typing "ab" <> [c 'x', c 'e']) start
        filter isExternal rs1 @?= [EditExternally s1.revision "ab"]
        text (fst (step defaultPlugins (millis 0) (Answer (Edited s1.revision "a\r\nb\r")) s1)) @?= "a\nb\n",
      testCase "history: back in the input, the cursor is where it was left" $ do
        let (s1, rs1) = run defaultPlugins (typing "ab" <> [key' ArrowDown, key' ArrowLeft, key' ArrowUp]) start
        q <- historyQuery rs1
        let s2 = fst (step defaultPlugins (millis 0) (Answer (Recalled q [HistoryEntry "x"])) s1)
            s3 = fst (run defaultPlugins [key' ArrowDown] s2)
        (text s2, text s3, s3.state.cursor) @?= ("x", "ab", offset 1),
      testCase "C-c interrupts, with an empty input and a later revision" $ do
        let s1 = fst (run defaultPlugins (typing "ab" <> [c 'x']) start)
            (s2, rs) = run defaultPlugins [c 'c'] s1
        (text s2, rs, s2.pending, s2.revision > s1.revision) @?= ("", [Interrupt], False, True),
      testCase "discardSince forgets the input, its undo and what was killed since, and keeps older kills" $ do
        let old = fst (run defaultPlugins (typing "old" <> [c 'u']) start)
            s1 = fst (run defaultPlugins (typing "new" <> [c 'u'] <> typing "er") old)
            s2 = discardSince old.state s1
        (text s2, s2.revision > s1.revision) @?= ("", True)
        text (fst (run defaultPlugins [c '_'] s2)) @?= ""
        text (fst (run defaultPlugins [c 'y'] s2)) @?= "old",
      testCase "history: up on the first line recalls, down comes back to the input" $ do
        let s1 = fst (run defaultPlugins (typing "dr") start)
            (s2, rs2) = run defaultPlugins [key' ArrowUp] s1
            q = HistoryQuery {from = s1.revision, matching = "", skip = 0, limit = historyPage}
        (text s2, filter isHistory rs2) @?= ("dr", [WantHistory q])
        let s3 = fst (step defaultPlugins (millis 0) (Answer (Recalled q [HistoryEntry "two", HistoryEntry "one"])) s2)
        text s3 @?= "two"
        let s4 = fst (run defaultPlugins [key' ArrowUp] s3)
        text s4 @?= "one"
        -- Fewer than asked for: there are no more, and nothing is asked.
        let (s5, rs5) = run defaultPlugins [key' ArrowUp] s4
        (text s5, filter isHistory rs5) @?= ("one", [])
        map text (scanl (\s k -> fst (run defaultPlugins [k] s)) s5 [key' ArrowDown, m 'n', m 'n'])
          @?= ["one", "two", "dr", "dr"],
      testCase "history: an answer for browsing that has ended is dropped" $ do
        let (s1, rs1) = run defaultPlugins [m 'p'] (fst (run defaultPlugins (typing "a") start))
            s2 = fst (run defaultPlugins (typing "b") s1)
        q <- historyQuery rs1
        text (fst (step defaultPlugins (millis 0) (Answer (Recalled q [HistoryEntry "old"])) s2)) @?= "ab",
      testCase "history: a motion in a recalled entry goes on browsing" $ do
        let (s1, rs1) = run defaultPlugins [m 'p'] start
        q <- historyQuery rs1
        let s2 = fst (step defaultPlugins (millis 0) (Answer (Recalled q [HistoryEntry "x\ny", HistoryEntry "z"])) s1)
            (s3, rs3) = run defaultPlugins [key' ArrowUp, key' ArrowUp] s2
        (text s2, text s3, filter isHistory rs3) @?= ("x\ny", "z", []),
      testCase "history: moves owed while a query is out are made when it is answered" $ do
        let (s1, rs1) = run defaultPlugins [m 'p', m 'p'] start
        q <- historyQuery rs1
        text (fst (step defaultPlugins (millis 0) (Answer (Recalled q (map HistoryEntry ["a", "b", "c"]))) s1)) @?= "b",
      testCase "history: a copy made while browsing is still there back in the input" $ do
        let (s1, rs1) = run defaultPlugins (typing "dr" <> [m 'p']) start
        q <- historyQuery rs1
        let s2 = fst (step defaultPlugins (millis 0) (Answer (Recalled q [HistoryEntry "two"])) s1)
            -- Copy the entry (M-w) and store it in register q, neither of
            -- which changes its text, then go back to the input and put
            -- both in.
            browsing = [c ' ', c 'a', m 'w', c 'e', c ' ', c 'a', c 'x', key' (Char 'r'), key' (Char 's'), key' (Char 'q')]
            back = [m 'n', c 'y', c 'x', key' (Char 'r'), key' (Char 'i'), key' (Char 'q')]
        text (fst (run defaultPlugins (browsing <> back) s2)) @?= "drtwotwo",
      testCase "a paste's line breaks are line feeds" $
        text (fst (run defaultPlugins [Host (Paste "a\r\nb\rc")] start)) @?= "a\nb\nc",
      testCase "C-q inserts the next key's character" $
        text (fst (run defaultPlugins [c 'q', c 'j', c 'q', key' Tab, c 'q', key' (Char 'a')] start)) @?= "\n\ta",
      testCase "a modifier pressed alone neither ends a prefix nor answers C-q" $ do
        let shift = key' (Modifier LeftShift)
        text (fst (run defaultPlugins [c 'q', shift, c 'j'] start)) @?= "\n"
        let (s, rs) = run defaultPlugins (typing "ab" <> [c 'x', shift, c 'e']) start
        filter isExternal rs @?= [EditExternally s.revision "ab"],
      testCase "the external editor's answer waits for the hold, so Enter decides on the text it saw" $ do
        let p = defaultPlugins {validate = \_ _ -> NotReady}
            (s1, rs1) = run p (typing "ab" <> [c 'x', c 'e', key' Enter]) start
            r = s1.revision
        eRev <- case [r' | EditExternally r' _ <- rs1] of
          [r'] -> pure r'
          other -> fail (show other)
        let s2 = fst (step p (millis 0) (Answer (Edited eRev "new")) s1)
        (s2.holding, text s2) @?= (True, "ab")
        -- Submitted as it was; the held answer is then for an old input.
        let (s3, rs3) = step p (millis 0) (Answer (Validated r Complete)) s2
        (text s3, filter isSubmit rs3) @?= ("", [Submit "ab"]),
      testCase "history's answer waits for the hold, and a new line ends the browsing it was for" $ do
        let p = defaultPlugins {validate = \_ _ -> NotReady}
            (s1, rs1) = run p (typing "if" <> [m 'p', key' Enter]) start
            r = s1.revision
        q <- historyQuery rs1
        let s2 = fst (step p (millis 0) (Answer (Recalled q [HistoryEntry "old"])) s1)
        (s2.holding, text s2) @?= (True, "if")
        text (fst (step p (millis 0) (Answer (Validated r (Incomplete (Indent "  ")))) s2)) @?= "if\n  ",
      testCase "an answer that cannot change the text is not held" $ do
        let p = defaultPlugins {validate = \_ _ -> NotReady}
            s1 = fst (run p (typing "x" <> [key' Enter]) start)
            s2 = fst (step p (millis 0) (Answer (Hinted s1.revision (Just (Hint "h")))) s1)
        (s2.holding, s2.hint) @?= (True, Just (Hint "h")),
      testCase "registers: C-x r s and C-x r i name the register with the next key" $ do
        let keys =
              typing "ab"
                <> [c 'a', c ' ', c 'e', c 'x', key' (Char 'r'), key' (Char 's'), key' (Char 'q')]
                <> [c 'e', c 'x', key' (Char 'r'), key' (Char 'i'), key' (Char 'q')]
        text (fst (run defaultPlugins keys start)) @?= "abab",
      testCase "a key sequence bound to nothing is dropped" $ do
        let (s, rs) = run defaultPlugins ([c 'x', key' (Char 'z')] <> typing "a") start
        (text s, filter isSubmit rs) @?= ("a", []),
      testCase "structural selection expands to brackets, and shrinks back" $ do
        let s1 = fst (run defaultPlugins (typing "f(a, [b])" <> [c 'a'] <> replicate 6 (c 'f')) start)
            sel s = (s.state.cursor, s.state.selection.anchor)
            up = withAlt (key ArrowUp)
            down = withAlt (key ArrowDown)
            states = scanl (\s k -> fst (run defaultPlugins [chordI k] s)) s1 [up, up, up, down, down]
        map sel states
          @?= [ (offset 6, Nothing),
                (offset 8, Just (offset 5)),
                (offset 9, Just (offset 1)),
                (offset 9, Just (offset 1)),
                (offset 8, Just (offset 5)),
                (offset 6, Nothing)
              ],
      testCase "the external editor's text replaces the input, as one step to undo" $ do
        let (s1, rs1) = run defaultPlugins (typing "ab" <> [c 'x', c 'e']) start
            r = s1.revision
        filter isExternal rs1 @?= [EditExternally r "ab"]
        let s2 = fst (step defaultPlugins (millis 0) (Answer (Edited r "new")) s1)
        text s2 @?= "new"
        text (fst (run defaultPlugins [c '_'] s2)) @?= "ab"
        text (fst (step defaultPlugins (millis 0) (Answer (Edited r "late")) s2)) @?= "new",
      testCase "an application command is passed on" $ do
        let km = bind (withCtrl (key (Char 't')) :| []) (App "mine") emacs
            (_, rs) = run defaultPlugins [c 't'] (editor km :: EditorState Text)
        rs @?= [RunApp "mine"],
      testCase "the kill ring outlives a submission" $
        text (fst (run defaultPlugins (typing "ab" <> [c 'u', key' Enter, c 'y']) start)) @?= "ab",
      testCase "Tab asks for completions, and the answer opens the menu" $ do
        let (s1, rs1) = run defaultPlugins (typing "pr" <> [key' Tab]) start
        [r | r@WantCompletion {} <- rs1] @?= [WantCompletion s1.revision "pr" (offset 2)]
        let s2 = fst (step defaultPlugins (millis 0) (Answer (Completed s1.revision (completions 0 2 ["print", "property", "prod"]))) s1)
        fmap (.index) s2.menu @?= Just 0
        -- Tab and down move on, up and Shift-Tab back; Enter takes the chosen one.
        let s3 = fst (run defaultPlugins [key' Tab, key' ArrowDown, key' ArrowUp, chordI (withShift (key Tab)), key' Tab] s2)
        fmap (.index) s3.menu @?= Just 1
        let s4 = fst (run defaultPlugins [key' Enter] s3)
        (text s4, s4.state.cursor, isJust s4.menu) @?= ("property", offset 8, False),
      testCase "one candidate is put in at once" $ do
        let s1 = fst (run defaultPlugins (typing "x = pr" <> [key' Tab]) start)
            s2 = fst (step defaultPlugins (millis 0) (Answer (Completed s1.revision (completions 4 6 ["print"]))) s1)
        (text s2, isJust s2.menu) @?= ("x = print", False),
      testCase "Tab with completions in hand puts the one candidate in, asking for one hint" $ do
        let s1 = fst (run defaultPlugins (typing "pr") start)
            s2 = fst (step defaultPlugins (millis 0) (Answer (Completed s1.revision (completions 0 2 ["print"]))) s1)
            (s3, rs3) = run defaultPlugins [key' Tab] s2
        (text s3, rs3) @?= ("print", [WantHint s3.revision "print"]),
      testCase "completions for an old revision open nothing" $ do
        let s1 = fst (run defaultPlugins (typing "pr" <> [key' Tab]) start)
            s2 = fst (run defaultPlugins (typing "o") s1)
            s3 = fst (step defaultPlugins (millis 0) (Answer (Completed s1.revision (completions 0 2 ["print", "prod"]))) s2)
        (text s3, isJust s3.menu) @?= ("pro", False),
      testCase "regression 54: a motion before the completions come keeps the menu shut" $ do
        let s1 = fst (run defaultPlugins (typing "x pr" <> [key' Tab, c 'a']) start)
            s2 = fst (step defaultPlugins (millis 0) (Answer (Completed s1.revision (completions 2 4 ["print", "prod"]))) s1)
        isJust s2.menu @?= False,
      testCase "regression 59: a history key or a failed expansion before the completions come keeps the menu shut" $ do
        let shut ks =
              let s1 = fst (run defaultPlugins (typing "pr" <> [key' Tab] <> ks) start)
               in isJust (fst (step defaultPlugins (millis 0) (Answer (Completed s1.revision (completions 0 2 ["print", "prod"]))) s1)).menu
        (shut [key' ArrowUp], shut [m 'p'], shut [chordI (withAlt (key ArrowUp))]) @?= (False, False, False),
      testCase "regression 55: Tab outside the completions' range asks again" $ do
        let s1 = fst (run defaultPlugins (typing "x pr" <> [key' Tab, c 'a']) start)
            s2 = fst (step defaultPlugins (millis 0) (Answer (Completed s1.revision (completions 2 4 ["print", "prod"]))) s1)
            (s3, rs3) = run defaultPlugins [key' Tab] s2
        ([r | r@WantCompletion {} <- rs3], isJust s3.menu) @?= ([WantCompletion s3.revision "x pr" (offset 0)], False),
      testCase "Escape closes the menu; another key closes it and does what it does" $ do
        let s1 = open ["print", "prod"]
        let escaped = fst (run defaultPlugins [key' Escape] s1)
        (text escaped, isJust escaped.menu) @?= ("pr", False)
        let s2 = fst (run defaultPlugins (typing "x") s1)
        (text s2, isJust s2.menu) @?= ("prx", False),
      testCase "history search: typing asks for matches, and the input is kept until a match is taken" $ do
        let s0 = fst (run defaultPlugins (typing "dr") start)
            (s1, rs1) = run defaultPlugins [c 'r', key' (Char 'a'), key' (Char 'b')] s0
        [x.matching | WantHistory x <- rs1] @?= ["a", "ab"]
        q' <- historyQuery (drop 1 rs1)
        let s2 = fst (step defaultPlugins (millis 0) (Answer (Recalled q' [HistoryEntry "x ab", HistoryEntry "ab y", HistoryEntry "x ab"])) s1)
        (text s2, fmap (.needle) s2.search) @?= ("dr", Just "ab")
        -- C-r goes back to the older match, past the repeat; Enter takes it.
        let s3 = fst (run defaultPlugins [c 'r', key' Enter] s2)
        (text s3, s3.state.cursor, isJust s3.search) @?= ("ab y", offset 0, False)
        -- C-g leaves the input as it was.
        let s4 = fst (run defaultPlugins [c 'g'] s2)
        (text s4, isJust s4.search) @?= ("dr", False),
      testCase "history search: another key takes the match, then does what it does" $ do
        let s1 = searched "" "ab" ["x ab"]
            s2 = fst (run defaultPlugins [c 'e'] s1)
        (text s2, s2.state.cursor, isJust s2.search) @?= ("x ab", offset 4, False)
        -- Undo goes back to the match as it was taken, an undo tree of its own.
        text (fst (run defaultPlugins (typing "!" <> [c '_']) s2)) @?= "x ab",
      testCase "regression 56: moving on past a taken match puts the input back, and moving back browses from the newest" $ do
        let s0 = fst (run defaultPlugins (typing "dr") start)
            (s1, rs1) = run defaultPlugins [c 'r', key' (Char 'a')] s0
        q <- historyQuery rs1
        let s2 = fst (step defaultPlugins (millis 0) (Answer (Recalled q [HistoryEntry "x a"])) s1)
            s3 = fst (run defaultPlugins [key' Enter] s2)
        text s3 @?= "x a"
        let s4 = fst (run defaultPlugins [key' ArrowDown] s3)
        (text s4, s4.state.cursor) @?= ("dr", offset 2)
        let (s5, rs5) = run defaultPlugins [key' ArrowUp] s3
        ([(x.matching, x.skip) | WantHistory x <- rs5], text s5) @?= ([("", 0)], "x a"),
      testCase "history search: a move past the matches fails, and an answer for another text is dropped" $ do
        let (s1, rs1) = run defaultPlugins [c 'r', key' (Char 'a')] start
        q <- historyQuery rs1
        let s2 = fst (run defaultPlugins [key' (Char 'b')] s1)
            s3 = fst (step defaultPlugins (millis 0) (Answer (Recalled q [HistoryEntry "a"])) s2)
        (fmap (.needle) s3.search, text (fst (run defaultPlugins [key' Enter] s3))) @?= (Just "ab", "")
        let s4 = searched "" "a" ["a"]
        fmap failing (fst (run defaultPlugins [c 'r'] s4)).search @?= Just True
        fmap failing (fst (run defaultPlugins [c 's'] s4)).search @?= Just True,
      testCase "regression 60: an answer for a text deleted from the search does not stop that text being asked for again" $ do
        let (s1, rs1) = run defaultPlugins [c 'r', key' (Char 'a'), key' Backspace] start
        q <- historyQuery rs1
        let s2 = fst (step defaultPlugins (millis 0) (Answer (Recalled q [HistoryEntry "x a"])) s1)
            (_, rs3) = run defaultPlugins [key' (Char 'a')] s2
        [x.matching | WantHistory x <- rs3] @?= ["a"],
      testCase "regression 61: a history move still owed when a search starts does not change the input" $ do
        let s0 = fst (run defaultPlugins (typing "dr") start)
            (s1, rs1) = run defaultPlugins [key' ArrowUp, c 'r'] s0
        q <- historyQuery rs1
        let s2 = fst (step defaultPlugins (millis 0) (Answer (Recalled q [HistoryEntry "old"])) s1)
        (text s2, isJust s2.search) @?= ("dr", True),
      testCase "regression 62: completions not for the cursor give up a waiting menu, so Tab asks again" $ do
        let s1 = fst (run defaultPlugins (typing "x pr" <> [key' Tab]) start)
            s2 = fst (step defaultPlugins (millis 0) (Answer (Completed s1.revision (completions 0 1 ["print", "prod"]))) s1)
            (s3, rs3) = run defaultPlugins [key' Tab] s2
        ([r | r@WantCompletion {} <- rs3], isJust s3.menu) @?= ([WantCompletion s3.revision "x pr" (offset 4)], False),
      testCase "regression 63: the external editor's text, come during a search, ends the search and replaces the input" $ do
        let (s1, rs1) = run defaultPlugins (typing "ab" <> [c 'x', c 'e', c 'r', key' (Char 'a')]) start
        r <- case [r' | EditExternally r' _ <- rs1] of
          [r'] -> pure r'
          other -> fail (show other)
        let s2 = fst (step defaultPlugins (millis 0) (Answer (Edited r "new")) s1)
        (text s2, isJust s2.search) @?= ("new", False)
        text (fst (run defaultPlugins [c '_'] s2)) @?= "ab",
      testCase "regression 64: a prefix before the completions come keeps the menu shut" $ do
        let s1 = fst (run defaultPlugins (typing "pr" <> [key' Tab, c 'x']) start)
            answered cs = fst (step defaultPlugins (millis 0) (Answer (Completed s1.revision (completions 0 2 cs))) s1)
            several = answered ["print", "prod"]
            single = answered ["print"]
        (isJust several.menu, several.pending, text single, isJust single.menu) @?= (False, True, "pr", False),
      testCase "regression 65: a move that waits for the next page is not failing" $ do
        let (s1, rs1) = run defaultPlugins [c 'r', key' (Char 'a')] start
        q <- historyQuery rs1
        -- A full page of one match, repeated: one match loaded, and more to come.
        let s2 = fst (step defaultPlugins (millis 0) (Answer (Recalled q (replicate (fromIntegral historyPage) (HistoryEntry "x a")))) s1)
            s3 = fst (run defaultPlugins [c 's'] s2)
            (s4, rs4) = run defaultPlugins [c 'r'] s3
        fmap failing s3.search @?= Just True
        (fmap failing s4.search, [x.skip | WantHistory x <- rs4]) @?= (Just False, [historyPage]),
      testCase "regression 67: typing keeps the match shown while it contains the text, so Enter takes it before the answer" $ do
        let s1 = searched "" "pr" ["print 1", "print 2", "print 3"]
            (s2, rs2) = run defaultPlugins [c 'r', key' (Char 'i')] s1
        fmap (fmap fst . showing) s2.search @?= Just (Just "print 2")
        text (fst (run defaultPlugins [key' Enter] s2)) @?= "print 2"
        -- A move before the answer goes on from the match kept.
        q <- historyQuery rs2
        let s3 = fst (run defaultPlugins [c 'r'] s2)
            s4 = fst (step defaultPlugins (millis 0) (Answer (Recalled q (map HistoryEntry ["print 1", "print 2", "print 3"]))) s3)
        fmap (fmap fst . showing) s4.search @?= Just (Just "print 3"),
      testCase "regression 68: Enter with no match shown waits for the answer, and the keys after it go in order" $ do
        let (s1, rs1) = run defaultPlugins [c 'r', key' (Char 'a'), key' Enter, c 'e', key' (Char 'z')] start
        q <- historyQuery rs1
        (text s1, isJust s1.search) @?= ("", True)
        let s2 = fst (step defaultPlugins (millis 0) (Answer (Recalled q [HistoryEntry "x a"])) s1)
        (text s2, isJust s2.search) @?= ("x az", False)
        -- C-c does not wait.
        let s3 = fst (run defaultPlugins [c 'c'] s1)
        (text s3, isJust s3.search) @?= ("", False),
      testCase "history search: a move waits for the next page" $ do
        let (s1, rs1) = run defaultPlugins [c 'r', key' (Char 'e')] start
        q <- historyQuery rs1
        let page = [HistoryEntry ("e" <> show i) | i <- [1 .. historyPage]]
            s2 = fst (step defaultPlugins (millis 0) (Answer (Recalled q page)) s1)
            (s3, rs3) = run defaultPlugins (replicate (fromIntegral historyPage) (c 'r')) s2
        [(x.matching, x.skip) | WantHistory x <- rs3] @?= [("e", historyPage)]
        q2 <- historyQuery rs3
        let s4 = fst (step defaultPlugins (millis 0) (Answer (Recalled q2 [HistoryEntry "older e"])) s3)
        text (fst (run defaultPlugins [key' Enter] s4)) @?= "older e",
      testCase "the hint is taken by a motion on from the end: all of it, or a word" $ do
        let s1 = fst (run defaultPlugins (typing "pr") start)
            s2 = fst (step defaultPlugins (millis 0) (Answer (Hinted s1.revision (Just (Hint "int(x) y")))) s1)
        text (fst (run defaultPlugins [key' ArrowRight] s2)) @?= "print(x) y"
        text (fst (run defaultPlugins [c 'e'] s2)) @?= "print(x) y"
        text (fst (run defaultPlugins [m 'f'] s2)) @?= "print"
        -- Not at the end, a motion only moves.
        let s3 = fst (run defaultPlugins [c 'b'] s2)
        (text (fst (run defaultPlugins [c 'f'] s3)), s3.hint) @?= ("pr", Just (Hint "int(x) y")),
      testProperty "revisions only grow, and one revision is one text" $
        forAll genSession $ \is ->
          let seen = session is
              revs = map fst seen
              texts = Map.fromListWith (\a b -> if a == b then a else "<two texts>") seen
           in cover 20 (any isHistoryKey is) "browses history" $
                counterexample (show seen) $
                  (and (zipWith (<=) revs (drop 1 revs)), filter (== "<two texts>") (Map.elems texts)) === (True, []),
      testProperty "an answer for any earlier revision is dropped" $
        forAll genSession $ \is ->
          let seen = session is
              final = fst (drive is)
              hinted r = (fst (step defaultPlugins (millis 0) (Answer (Hinted r (Just (Hint "h")))) final)).hint
           in conjoin [counterexample (show r) (hinted r === final.hint) | (r, _) <- seen, r /= final.revision]
    ]

type Ed = EditorState ()

-- | Completions replacing a range, with no details.
completions :: Word -> Word -> [Text] -> CompletionList
completions a b cs = CompletionList (range (offset a) (offset b)) [Candidate x Nothing | x <- cs]

-- | An editor holding "pr", with the menu open on candidates for it.
open :: [Text] -> Ed
open cs =
  let s1 = fst (run defaultPlugins (typing "pr" <> [key' Tab]) start)
   in fst (step defaultPlugins (millis 0) (Answer (Completed s1.revision (completions 0 2 cs))) s1)

-- | An editor with an input, searching the history for a text, the history
-- answering with these matches and no more.
searched :: Text -> Text -> [Text] -> Ed
searched input needle ms =
  let (s1, rs) = run defaultPlugins (typing input <> [c 'r'] <> typing needle) start
   in foldl' (\s q -> fst (step defaultPlugins (millis 0) (Answer (Recalled q (map HistoryEntry ms))) s)) s1 [q | WantHistory q <- rs, q.matching == needle]

-- | An empty editor with the Emacs keymap.
start :: Ed
start = editor emacs

-- | The editor after inputs, ten milliseconds apart, and its requests.
run :: Plugins -> [EditorInput] -> EditorState app -> (EditorState app, [Request app])
run p is s0 = foldl' (\(s, rs) (i, n) -> second (rs <>) (step p (millis n) i s)) (s0, []) (zip is [0, 10 ..])

text :: EditorState app -> Text
text s = toText s.state.buffer

-- | A key pressed, with no modifiers.
key' :: Key -> EditorInput
key' = chordI . key

-- | A chord pressed.
chordI :: KeyChord -> EditorInput
chordI = Host . Key . keyEvent

-- | A letter with ctrl, and with alt.
c, m :: Char -> EditorInput
c = chordI . withCtrl . key . Char
m = chordI . withAlt . key . Char

-- | A text typed a character at a time.
typing :: Text -> [EditorInput]
typing = map (key' . Char) . toString

isSubmit, isHistory, isExternal :: Request app -> Bool
isSubmit = \case Submit _ -> True; _ -> False
isHistory = \case WantHistory _ -> True; _ -> False
isExternal = \case EditExternally {} -> True; _ -> False

-- | The one history query among requests.
historyQuery :: [Request app] -> IO HistoryQuery
historyQuery rs = case [q | WantHistory q <- rs] of
  [q] -> pure q
  other -> fail (show other)

isHistoryKey :: EditorInput -> Bool
isHistoryKey i = i `elem` [key' ArrowUp, key' ArrowDown, m 'p', m 'n']

-- | Keys of every kind the editor treats apart: typing, line breaks,
-- deletions, motions, history, undo, submission, interruption, prefixes.
genSession :: Gen [EditorInput]
genSession = do
  n <- chooseInt (0, 60)
  concat <$> vectorOf n genBurst
  where
    genBurst =
      frequency
        [ (6, typing . toText <$> listOf (elements "ab( )\n")),
          (3, flip replicate (key' ArrowUp) <$> chooseInt (1, 70)),
          (2, flip replicate (key' ArrowDown) <$> chooseInt (1, 5)),
          (4, pure <$> elements [key' Enter, key' Backspace, key' ArrowLeft, c 'a', c 'e', c 'u', c 'y', c '_', c '?', c 'c', c 'd', c 'x', m 'p', m 'n', c 'j']),
          (2, pure <$> elements [key' Tab, c 'r', c 's', c 'g', key' Escape, key' ArrowRight, m 'f']),
          (1, pure [Host (Paste "p\rq")])
        ]

-- | A history of a hundred entries, newest first, more than a page.
historyEntries :: [Text]
historyEntries = ["entry " <> show i <> if even i then "" else "\nline" | i <- [1 :: Int .. 100]]

-- | Each state's revision and text, driving the editor through inputs and
-- answering each history query at once.
session :: [EditorInput] -> [(Revision, Text)]
session = snd . drive

drive :: [EditorInput] -> (Ed, [(Revision, Text)])
drive = go start [] . zip [0 :: Word64, 300 ..]
  where
    go s acc [] = (s, reverse acc)
    go s acc ((t, i) : rest) =
      let (s', rs) = step defaultPlugins (millis t) i s
          answers =
            [(t, Answer (Recalled q (answerFor q))) | WantHistory q <- rs]
              <> [(t, Answer (Completed r (CompletionList (range x x) [Candidate "ab" Nothing, Candidate "(" Nothing]))) | WantCompletion r _ x <- rs]
       in go s' ((s'.revision, text s') : acc) (answers <> rest)
    answerFor q = map HistoryEntry (take (fromIntegral q.limit) (drop (fromIntegral q.skip) (filter (q.matching `T.isInfixOf`) historyEntries)))
