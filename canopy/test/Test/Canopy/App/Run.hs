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
import Canopy.Session.Block (Block (..), BlockStatus (..))
import Canopy.Session.Store (blocks)
import Data.ByteString qualified as BS
import Effectful (runEff)
import Effectful.Error.Static (runErrorNoCallStack)
import Effectful.State.Static.Local (evalState, modify, state)
import Ghostty.Effectful (runGhostty)
import Ghostty.Effectful.Terminal (terminalConfig, withTerminal)
import System.Exit (ExitCode (..))
import System.Posix.Process qualified as Process
import Tendril.Editor (millis)
import Tendril.Effect (runCompleterFromHistory, runHistoryPure)
import Tendril.Term.Input (InputEvent (Paste))
import Test.Canopy.App.Update (cooked, ctrl, enter, keys, testSettings, testSize)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))

tests :: TestTree
tests =
  testGroup
    "Canopy.App.Run"
    [ testCase "a session: a prompt, an input, its output, the next prompt, C-d" $ do
        (m, drawn) <-
          play
            [ Change cooked,
              Write prompt,
              Expect (Sent "1+1\n"),
              Write ("1+1\r\n" <> outputStart <> "=> 1+1\r\n" <> ended "0" <> prompt),
              Expect (Sent "\EOT"),
              Exit (Process.Exited ExitSuccess)
            ]
            [keys "1+1" <> [enter], [ctrl 'd']]
        m.child @?= Exited (ExitedWith (Just (Process.Exited ExitSuccess)))
        assertBool "done" m.done
        assertBool "the input was committed" (any isCommitted drawn)
        viaNonEmpty last drawn @?= Just (Live Nothing)
        toList (blocks m.store) @?= [Block "1+1" "=> 1+1" (Just Succeeded)],
      testCase "blocks are the same wherever the output is split" $ do
        let reply = "a\r\n" <> outputStart <> "one\r\n\r\n  two  \r\n" <> ended "0" <> prompt
            failing = "b\r\n" <> "\ESC]133;C\ESC\\\ESC[31mred\ESC[0m, no line end" <> "\ESC]133;D;1\ESC\\" <> prompt
            expected = [Block "a" "one\r\n\r\n  two  " (Just Succeeded), Block "b" "\ESC[0m\ESC[38;5;1mred\ESC[0m, no line end" (Just Failed)]
        for_ [1 .. BS.length reply] $ \n -> do
          (m, _) <- play (session [chunks n reply, chunks n failing] []) [keys "a" <> [enter], keys "b" <> [enter]]
          (n, toList (blocks m.store)) @?= (n, expected),
      -- In the same write as the block's end, so only the cut at the mark
      -- keeps them apart.
      testCase "a finished block is unchanged by a later clear, a reset and pruning" $
        for_ [("clear", "\ESC[H\ESC[2J\ESC[3J"), ("reset", "\ESCc"), ("pruning", BS.concat (replicate 20000 "later\r\n"))] $ \(name, later) -> do
          m <- output [outputStart <> "kept\r\n" <> ended "0" <> later <> prompt]
          (name :: Text, contents m) @?= (name, ["kept"])
          -- The next block's output is found all the same.
          (m', _) <-
            play
              (session [[outputStart <> "kept\r\n" <> ended "0" <> later <> prompt], [outputStart <> "next\r\n" <> ended "0" <> prompt]] [])
              [keys "a" <> [enter], keys "b" <> [enter]]
          (name, contents m') @?= (name, ["kept", "next"]),
      testCase "a line that wrapped is captured as one line" $ do
        m <- output [outputStart <> BS.replicate 200 0x78 <> "\r\n" <> ended "0" <> prompt]
        contents m @?= [BS.replicate 200 0x78],
      testCase "output that ends at the last column is captured whole" $ do
        m <- output ["a\r\n" <> outputStart <> BS.replicate 80 0x78 <> ended "0" <> prompt]
        contents m @?= [BS.replicate 80 0x78],
      testCase "no output is an empty block" $ do
        m <- output [outputStart <> ended "0" <> prompt]
        contents m @?= [""],
      testCase "a block that clears the screen or resets the terminal is what it wrote after" $
        for_ ["\ESC[H\ESC[2J", "\ESCc"] $ \clear -> do
          m <- output ["1\r\n2\r\n3\r\n" <> outputStart <> "before\r\n" <> clear <> "after\r\n" <> ended "0" <> prompt]
          contents m @?= ["after"],
      testCase "a block that resets the terminal keeps what has scrolled since" $ do
        let after = BS.intercalate "\r\n" (replicate 60 "after")
        m <- output ["a\r\n" <> outputStart <> "before\r\n\ESCc" <> after <> "\r\n" <> ended "0" <> prompt]
        contents m @?= [after],
      testCase "a full-screen program's marks do not move the watermark" $ do
        m <- output [outputStart <> "kept\r\n\ESC[?1049h\ESC]133;C\afull\ESC[?1049l" <> ended "0" <> prompt]
        contents m @?= ["kept"],
      testCase "a full-screen program's screen is no block's output" $ do
        (m, _) <- play [Write prompt, Expect (Sent "a\n"), Write (outputStart <> "\ESC[?1049h\r\nfull"), Exit (Process.Exited ExitSuccess)] [keys "a" <> [enter]]
        contents m @?= [""],
      -- Until M3.8, such a child's output starts with its echo of the input.
      testCase "a child that marks only its prompts has its blocks end at the next" $ do
        m <- output ["a\r\nout\r\n" <> prompt]
        toList (blocks m.store) @?= [Block "a" "a\r\nout" (Just Unknown)],
      testCase "regression 122: a prompt of two lines is one prompt" $ do
        let two = "\ESC]133;A;redraw=last\a\ESC]133;P;k=i\a~/dir\r\r\n\ESC]133;P;k=s\a$ \ESC]133;B\a"
        (m, _) <- play [Write two, Expect (Sent "a\n"), Write ("a\r\n" <> outputStart <> "out\r\n" <> ended "0" <> two)] [keys "a" <> [enter]]
        toList (blocks m.store) @?= [Block "a" "out" (Just Succeeded)],
      -- The queued input goes out only at the new prompt, also where that is on
      -- the screen's last row, as the old one was.
      testCase "regression 123: a new prompt is told from one drawn again by its row" $
        for_ ["", BS.concat (replicate 40 "\r\n")] $ \down -> do
          let again = "\r" <> prompt
          (m, _) <-
            play
              [ Write (down <> prompt),
                Expect (Sent "a\n"),
                Write ("a\r\n" <> outputStart <> "out\r\n" <> ended "0" <> prompt),
                Expect (Sent "# note\n"),
                Write (again <> again <> "# note\r\n" <> prompt),
                Expect (Sent "b\n"),
                Write ("b\r\n" <> outputStart <> "more\r\n" <> ended "0" <> prompt)
              ]
              [keys "a" <> [enter] <> keys "# note" <> [enter] <> keys "b" <> [enter]]
          toList (blocks m.store) @?= [Block "a" "out" (Just Succeeded), Block "# note" "# note" (Just Unknown), Block "b" "more" (Just Succeeded)],
      testCase "regression 131: a prompt on the alternate screen, left on by a killed program, is a new one" $ do
        (m, _) <-
          play
            [ Write prompt,
              Expect (Sent "a\n"),
              Write ("a\r\n" <> outputStart <> "\ESC[?1049h" <> ended "137" <> prompt),
              Expect (Sent "# note\n"),
              Write ("# note\r\n" <> prompt),
              Expect (Sent "b\n"),
              Write ("b\r\n" <> outputStart <> ended "0" <> prompt)
            ]
            [keys "a" <> [enter] <> keys "# note" <> [enter] <> keys "b" <> [enter]]
        m.queued @?= mempty
        map (.status) (toList (blocks m.store)) @?= [Just Failed, Just Unknown, Just Succeeded],
      testCase "regression 124: inputs typed before a prompt marked twice go out one at a time" $ do
        let twice = "\ESC]133;A;redraw=last\a\ESC]133;P;k=i\a$ \ESC]133;B\a"
            ran input out = Write (input <> "\r\n" <> outputStart <> out <> "\r\n" <> ended "0" <> twice)
        (m, _) <- play [Write twice, Expect (Sent "a\n"), ran "a" "one", Expect (Sent "b\n"), ran "b" "two"] [keys "a" <> [enter] <> keys "b" <> [enter]]
        toList (blocks m.store) @?= [Block "a" "one" (Just Succeeded), Block "b" "two" (Just Succeeded)],
      -- As bash does: the start marked before its line editor takes the
      -- terminal over, so an input sent at it is echoed, and the prompt is
      -- drawn a row lower.
      testCase "regression 125: an input echoed inside a prompt marked twice does not end it" $ do
        let start = "\ESC]133;A\a"
            rest = "\ESC]133;P;k=i\a$ \ESC]133;B\a"
            ran input out = Write (rest <> input <> "\r\n" <> outputStart <> out <> "\r\n" <> ended "0" <> start)
        (m, _) <-
          play
            [ Write (start <> rest),
              Expect (Sent "a\n"),
              Write ("a\r\n" <> outputStart <> "one\r\n" <> ended "0" <> start),
              Expect (Sent "b\n"),
              Write "b\r\n",
              ran "b" "two",
              Expect (Sent "c\n"),
              Write "c\r\n",
              ran "c" "three"
            ]
            [keys "a" <> [enter] <> keys "b" <> [enter] <> keys "c" <> [enter]]
        toList (blocks m.store) @?= [Block "a" "one" (Just Succeeded), Block "b" "two" (Just Succeeded), Block "c" "three" (Just Succeeded)],
      testCase "regression 126: a primary prompt's last line drawn again asks for nothing" $ do
        let two = "\ESC]133;A\a~/dir\r\n" <> lastLine
            lastLine = "\ESC]133;P;k=s\a$ \ESC]133;B\a"
        (m, _) <-
          play
            [ Write two,
              Expect (Sent "a\n"),
              Write ("\r" <> lastLine <> "a\r\n" <> outputStart <> "one\r\n" <> ended "0" <> two),
              Expect (Sent "b\n"),
              Write ("b\r\n" <> outputStart <> "two\r\n" <> ended "0" <> two)
            ]
            [keys "a" <> [enter] <> keys "b" <> [enter]]
        toList (blocks m.store) @?= [Block "a" "one" (Just Succeeded), Block "b" "two" (Just Succeeded)],
      -- As kitty's bash integration does, which never marks a prompt's end.
      testCase "regression 132: an unfinished input is continued by a child that never marks a prompt's end" $ do
        let start = "\ESC]133;D;0\a\ESC]133;A\a$ "
            more = "\ESC]133;A;k=s\a> "
        (m, _) <-
          play
            [ Write start,
              Expect (Sent "a\n"),
              Write ("a\r\n" <> outputStart <> "one\r\n" <> start),
              Expect (Sent "for\n"),
              Write ("for\r\n" <> more),
              Expect (Sent "done\n"),
              Write ("done\r\n" <> outputStart <> "two\r\n" <> start)
            ]
            [keys "a" <> [enter] <> keys "for" <> [enter] <> keys "done" <> [enter]]
        toList (blocks m.store) @?= [Block "a" "one" (Just Succeeded), Block "for\ndone" "two" (Just Succeeded)],
      testCase "regression 127: each line of an input has its output, from a child that marks only its prompts" $ do
        (m, _) <-
          play
            [Write prompt, Expect (Sent "a\nb\n"), Write ("a\r\none\r\n" <> prompt <> "b\r\ntwo\r\n" <> prompt)]
            [[HostInput (millis 1) (Paste "a\nb"), enter]]
        toList (blocks m.store) @?= [Block "a\nb" "a\r\none" (Just Unknown), Block "" "b\r\ntwo" (Just Unknown)]
        -- A shell marks the end of a syntax error, and not its start.
        (m', _) <-
          play
            [Write prompt, Expect (Sent "a\n)\n"), Write ("a\r\n" <> outputStart <> "one\r\n" <> ended "0" <> prompt <> ")\r\nerror\r\n" <> ended "2" <> prompt)]
            [[HostInput (millis 1) (Paste "a\n)"), enter]]
        toList (blocks m'.store) @?= [Block "a\n)" "one" (Just Succeeded), Block "" ")\r\nerror" (Just Failed)],
      testCase "regression 129: a later line that the child exits in has its output, from a child that marks only its prompts" $ do
        (m, _) <-
          play
            [Write prompt, Expect (Sent "a\nexit\n"), Write ("a\r\none\r\n" <> prompt <> "exit\r\nbye\r\n"), Exit (Process.Exited ExitSuccess)]
            [[HostInput (millis 1) (Paste "a\nexit"), enter]]
        toList (blocks m.store) @?= [Block "a\nexit" "a\r\none" (Just Unknown), Block "" "exit\r\nbye" (Just Unknown)],
      testCase "a block the child exits in keeps its output" $ do
        (m, _) <- play [Write prompt, Expect (Sent "a\n"), Write (outputStart <> "bye\r\n"), Exit (Process.Exited ExitSuccess)] [keys "a" <> [enter]]
        toList (blocks m.store) @?= [Block "a" "bye" (Just Unknown)]
    ]
  where
    isCommitted = \case
      Committed _ -> True
      Live _ -> False
    contents m = map (.content) (toList (blocks m.store))
    outputStart = "\ESC]133;C\a"
    ended st = "\ESC]133;D;" <> st <> "\a"
    prompt = "\ESC]133;A\afake> \ESC]133;B\a"
    -- One input, @a@, and what the child writes for it.
    output ws = fst <$> play (session [ws] []) [keys "a" <> [enter]]
    -- A prompt, then for each input what the child writes. The host's events
    -- run out before the child exits, which ends the loop.
    session replies end =
      Write prompt : concat [Expect (Sent (input <> "\n")) : map Write ws | (input, ws) <- zip ["a", "b"] replies] <> end
    chunks n bs = if BS.null bs then [] else let (a, b) = BS.splitAt n bs in a : chunks n b

-- | Run a whole session against a scripted child and host: the model it ends
-- with, and what was drawn.
play :: [Step] -> [[Event]] -> IO (Model, [Drawn])
play script bursts = do
  grid <- maybe (assertFailure "no grid") pure (gridSize testSize)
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
      $ \t ->
        runHostScripted (state @[Event] (,[])) bursts (eventLoop t (initialModel testSettings testSize))
  case r of
    Right (Right done) -> pure done
    Right (Left mismatch) -> assertFailure ("libghostty-vt: " <> show mismatch)
    Left e -> assertFailure ("the script: " <> show e)
