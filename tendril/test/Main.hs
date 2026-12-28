module Main (main) where

import Test.Tasty (defaultMain, testGroup)
import Test.Tendril qualified
import Test.Tendril.Demo qualified
import Test.Tendril.Edit.Bracket qualified
import Test.Tendril.Edit.Command qualified
import Test.Tendril.Edit.KillRing qualified
import Test.Tendril.Edit.Mode qualified
import Test.Tendril.Edit.Undo qualified
import Test.Tendril.Editor qualified
import Test.Tendril.Effect qualified
import Test.Tendril.Keymap qualified
import Test.Tendril.Keymap.Emacs qualified
import Test.Tendril.Render qualified
import Test.Tendril.Render.Diff qualified
import Test.Tendril.Run qualified
import Test.Tendril.Term.Caps qualified
import Test.Tendril.Term.Input qualified
import Test.Tendril.Term.Roundtrip qualified
import Test.Tendril.Term.Screen qualified
import Test.Tendril.Term.Tty qualified
import Test.Tendril.Text.Buffer qualified
import Test.Tendril.Text.Grapheme qualified
import Test.Tendril.Text.Oracle qualified
import Test.Tendril.Text.Unicode qualified
import Test.Tendril.Text.Units qualified
import Test.Tendril.Text.Width qualified
import Test.Tendril.Widget qualified

main :: IO ()
main =
  defaultMain $
    testGroup
      "tendril-test"
      [ Test.Tendril.tests,
        Test.Tendril.Text.Unicode.tests,
        Test.Tendril.Text.Units.tests,
        Test.Tendril.Text.Grapheme.tests,
        Test.Tendril.Text.Width.tests,
        Test.Tendril.Text.Oracle.tests,
        Test.Tendril.Text.Buffer.tests,
        Test.Tendril.Edit.KillRing.tests,
        Test.Tendril.Edit.Bracket.tests,
        Test.Tendril.Edit.Command.tests,
        Test.Tendril.Edit.Mode.tests,
        Test.Tendril.Edit.Undo.tests,
        Test.Tendril.Editor.tests,
        Test.Tendril.Effect.tests,
        Test.Tendril.Keymap.tests,
        Test.Tendril.Keymap.Emacs.tests,
        Test.Tendril.Term.Input.tests,
        Test.Tendril.Term.Roundtrip.tests,
        Test.Tendril.Term.Caps.tests,
        Test.Tendril.Term.Tty.tests,
        Test.Tendril.Render.tests,
        Test.Tendril.Render.Diff.tests,
        Test.Tendril.Widget.tests,
        Test.Tendril.Term.Screen.tests,
        Test.Tendril.Run.tests,
        Test.Tendril.Demo.tests
      ]
