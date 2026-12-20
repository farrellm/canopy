-- | The whole loop (DESIGN.md §11.4): 'eventLoop' over a scripted host, a
-- scripted child and a real libghostty terminal, so 'update', the commands'
-- interpreter and the child's terminal emulator run together with no
-- thread and no pseudo-terminal.
module Test.Canopy.App.Run (tests) where

import Canopy.App.Event (Event (..))
import Canopy.App.Host (Drawn (..), runHostScripted)
import Canopy.App.Interpret (gridSize)
import Canopy.App.Model (ChildState (..), ExitStatus (..), Model (..), initialModel)
import Canopy.App.Run (eventLoop)
import Canopy.Child (Script (..), ScriptError, Sent (..), Step (..), runChildScripted)
import Canopy.Child.Model (Termios (..))
import Effectful (runEff)
import Effectful.Error.Static (runErrorNoCallStack)
import Effectful.State.Static.Local (evalState, modify, state)
import Ghostty.Effectful (runGhostty)
import Ghostty.Effectful.Terminal (terminalConfig, withTerminal)
import System.Exit (ExitCode (..))
import System.Posix.Process qualified as Process
import Tendril.Editor (millis)
import Tendril.Effect (runCompleterFromHistory, runHistoryPure)
import Tendril.Keymap (Key (..), key, withCtrl)
import Tendril.Term.Input (InputEvent (..), keyEvent)
import Test.Canopy.App.Update (enter, keys, testSettings, testSize)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))

tests :: TestTree
tests =
  testGroup
    "Canopy.App.Run"
    [ testCase "a session: a prompt, an input, its output, the next prompt, C-d" $ do
        let prompt = "\ESC]133;A\afake> \ESC]133;B\a"
            script =
              Runs
                [ Change cooked,
                  Write prompt,
                  Expect (Sent "1+1\n"),
                  Write ("1+1\r\n\ESC]133;C\a=> 1+1\r\n\ESC]133;D;0\a" <> prompt),
                  Expect (Sent "\EOT"),
                  Exit (Process.Exited ExitSuccess)
                ]
            bursts = [keys "1+1" <> [enter], [HostInput (millis 3) (Key (keyEvent (withCtrl (key (Char 'd')))))]]
        grid <- maybe (assertFailure "no grid") pure (gridSize testSize)
        r <-
          runEff
            . fmap fst
            . runHistoryPure []
            . runCompleterFromHistory
            . runErrorNoCallStack @ScriptError
            . evalState @[Event] []
            . runChildScripted (\e -> modify @[Event] (<> [FromChild e])) [script]
            . runGhostty
            $ withTerminal (terminalConfig grid)
            $ \t ->
              runHostScripted (state @[Event] (,[])) bursts (eventLoop t (initialModel testSettings testSize))
        case r of
          Right (Right (m, drawn)) -> do
            m.child @?= Exited (ExitedWith (Just (Process.Exited ExitSuccess)))
            assertBool "done" m.done
            assertBool "the input was committed" (any isCommitted drawn)
            viaNonEmpty last drawn @?= Just (Live Nothing)
          Right (Left mismatch) -> assertFailure ("libghostty-vt: " <> show mismatch)
          Left e -> assertFailure ("the script: " <> show e)
    ]
  where
    cooked = Termios {canonical = True, echo = True, echoNewline = False, signals = True, interrupt = Just 3, endOfFile = Just 4}
    isCommitted = \case
      Committed _ -> True
      Live _ -> False
