-- | What the suites that run the whole loop share: the session itself, and
-- what the fake child writes.
module Test.Canopy.App.Support
  ( -- * A session
    playWith,
    runShell,
    withEffTimeout,

    -- * What the child writes
    prompt,
    outputStart,
    ended,
    chunks,
  )
where

import Canopy.App.Event (Event (FromChild))
import Canopy.App.Host (Drawn, Host, runHostScripted)
import Canopy.App.Interpret (gridSize)
import Canopy.App.Model (Model, Settings, initialModel)
import Canopy.App.Run (eventLoop)
import Canopy.Child (Child, Script (..), ScriptError, Step, runChildScripted)
import Data.ByteString qualified as BS
import Effectful (Eff, IOE, UnliftStrategy (..), runEff, withEffToIO, (:>))
import Effectful.Error.Static (runErrorNoCallStack)
import Effectful.State.Static.Local (evalState, modify, state)
import Ghostty.Effectful (Ghostty, runGhostty)
import Ghostty.Effectful.Terminal (Terminal, terminalConfig, withTerminal)
import System.Timeout (timeout)
import Tendril.Effect (Completer, History, runCompleterFromHistory, runHistoryPure)
import Tendril.Term.Input (Size)
import Test.Tasty.HUnit (assertFailure)

-- | Run a whole session against a scripted child and host, of this size: the
-- model it ends with, and what was drawn, in order.
playWith :: Settings -> Size -> [Step] -> [[Event]] -> IO (Model, [Drawn])
playWith settings size script bursts = runShell size script bursts (\t -> eventLoop t (initialModel settings size))

-- | Run an action of the loop's thread, over a scripted child and host of this
-- size and a terminal: what it returns, and what was drawn, in order.
runShell ::
  Size ->
  [Step] ->
  [[Event]] ->
  (forall s es. (Host :> es, Child :> es, Ghostty :> es, History :> es, Completer :> es) => Terminal s -> Eff es a) ->
  IO (a, [Drawn])
runShell size script bursts act = do
  grid <- maybe (assertFailure "no grid") pure (gridSize size)
  r <-
    runEff
      . fmap fst
      . runHistoryPure []
      . runCompleterFromHistory
      . runErrorNoCallStack @ScriptError
      . evalState @[Event] []
      . runChildScripted (\e -> modify @[Event] (<> [FromChild e])) [Runs script]
      . runGhostty
      $ withTerminal (terminalConfig grid)
      $ \t -> runHostScripted (state @[Event] (,[])) bursts (act t)
  case r of
    Right (Right done) -> pure done
    Right (Left mismatch) -> assertFailure ("libghostty-vt: " <> show mismatch)
    Left e -> assertFailure ("the script: " <> show e)

-- | Run the action, or 'Nothing' if it took longer than the microseconds.
withEffTimeout :: (IOE :> es) => Int -> Eff es a -> Eff es (Maybe a)
withEffTimeout us act = withEffToIO SeqUnlift $ \run -> timeout us (run act)

-- | A prompt, with its marks.
prompt :: ByteString
prompt = "\ESC]133;A\afake> \ESC]133;B\a"

-- | The mark of an input's output starting.
outputStart :: ByteString
outputStart = "\ESC]133;C\a"

-- | The mark of its end, with this status.
ended :: ByteString -> ByteString
ended st = "\ESC]133;D;" <> st <> "\a"

-- | The bytes in parts of this many.
chunks :: Int -> ByteString -> [ByteString]
chunks n bs = if BS.null bs then [] else let (a, b) = BS.splitAt n bs in a : chunks n b
