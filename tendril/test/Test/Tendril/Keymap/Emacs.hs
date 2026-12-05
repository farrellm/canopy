-- | The Emacs keymap (DESIGN.md §5.4): no two of its bindings conflict, none
-- starts with a chord that types a character, and its keys do what Emacs's
-- do.
module Test.Tendril.Keymap.Emacs (tests) where

import Tendril.Edit.Command (Command (..), MenuId (..), RegisterUse (..), SearchKind (..))
import Tendril.Edit.Motion (Motion (..))
import Tendril.Keymap (Key (..), KeyChord, Lookup (..), conflicts, describe, key, printableStarts, toBindings, walk, withAlt, withCtrl, withShift)
import Tendril.Keymap.Emacs (bindings, emacs)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))

tests :: TestTree
tests =
  testGroup
    "Tendril.Keymap.Emacs"
    [ testCase "no two bindings conflict" $
        conflicts (bindings @()) @?= [],
      testCase "every binding is in the keymap" $
        sortOn fst (toBindings (emacs @())) @?= sortOn fst (bindings @()),
      testCase "no binding starts with a chord that types a character" $
        map (map describe . toList) (printableStarts (emacs @())) @?= [],
      testCase "keys" $
        sequence_
          [ (describeAll ks, walk ks (emacs @())) @?= (describeAll ks, Bound cmd)
          | (ks, cmd) <-
              [ ([c 'a'], Move LineStart),
                ([c 'e'], Move LineEnd),
                ([m 'f'], Move NextWord),
                ([withCtrl (key ArrowLeft)], Move PrevWord),
                ([m '<'], Move BufferStart),
                ([m '>'], Move BufferEnd),
                ([withShift (key ArrowRight)], Select NextCluster),
                ([c ' '], SetMark),
                ([key Backspace], Delete PrevCluster),
                ([c 'd'], DeleteOrEndInput),
                ([c 'k'], Kill LineEnd),
                ([withAlt (key Backspace)], Kill PrevWord),
                ([c 'y'], Yank),
                ([m 'y'], YankPop),
                ([c '_'], Undo),
                ([c 'x', key (Char 'u')], Undo),
                ([withAlt (c '_')], Redo),
                ([c '?'], Redo),
                ([key Enter], AcceptOrNewline),
                ([withAlt (key Enter)], ForceNewline),
                ([c 'x', c 'e'], EditExternal),
                ([c 'q'], QuotedInsert),
                ([key Tab], OpenMenu Completions),
                ([c 'r'], HistorySearch SearchBackward),
                ([c 's'], HistorySearch SearchForward),
                ([c 'x', key (Char 'r'), key (Char 's')], AskRegister StoreInRegister),
                ([c 'x', key (Char 'r'), key (Char 'i')], AskRegister InsertFromRegister)
              ]
          ],
      testCase "C-x waits for the next chord" $
        case walk [c 'x'] (emacs @()) of
          Prefix _ -> pass
          other -> assertFailure (show other),
      testCase "a printable character is not bound" $
        walk [key (Char 'a')] (emacs @()) @?= Unbound,
      -- Regression 28 (DESIGN.md §5.4): M-_ was bound to Redo for Emacs's
      -- C-?, but Emacs binds undo-redo to C-? and C-M-_ only.
      testCase "regression 28: undo-redo is on C-? and C-M-_, not M-_" $ do
        walk [c '?'] (emacs @()) @?= Bound Redo
        walk [m '_'] (emacs @()) @?= Unbound
    ]
  where
    describeAll = map describe

c, m :: Char -> KeyChord
c = withCtrl . key . Char
m = withAlt . key . Char
