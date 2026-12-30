{-# LANGUAGE DuplicateRecordFields #-}

-- | The core as a pure function (DESIGN.md §11.4): 'update' on hand-written
-- event sequences, with no terminal and no thread.
module Test.Canopy.App.Update
  ( tests,
    testSettings,
    testSize,
    cooked,
    keys,
    enter,
    ctrl,
    pasted,
  )
where

import Canopy.App.Command (Command (..))
import Canopy.App.Event (Event (..), Place (..))
import Canopy.App.Model
import Canopy.App.Update (update)
import Canopy.App.View (Showing (..), noChildFrame, showing, view)
import Canopy.Child.Model (ChildEvent (..), ChildId (..), Launch (..), SpawnError (..), Termios (..))
import Canopy.Profile (Profile (..))
import Canopy.Profile.Builtin (generic)
import Canopy.Session.Block (Block (..), BlockId (..), BlockStatus (Succeeded), Piece (..), content)
import Canopy.Session.Block qualified as Block
import Canopy.Session.Frame (Slice (..))
import Canopy.Session.Store (blocks)
import Data.Text qualified as T
import Ghostty.Effectful.Color (Rgb (..), paletteFromList)
import Ghostty.Effectful.Event (PromptKind (..), PromptMark (..), PromptStep (..), TerminalEvent (..))
import Ghostty.Effectful.Point (Point (..))
import System.Exit (ExitCode (..))
import System.Posix.Process qualified as Process
import Tendril.Editor (HistoryQuery (..), defaultPlugins, millis)
import Tendril.Editor.View (defaultTheme)
import Tendril.Keymap (Key (..), key, withCtrl)
import Tendril.Term.Input (InputEvent (..), Size (..), keyEvent)
import Tendril.Text.Width (WidthMode (..))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))

tests :: TestTree
tests =
  testGroup
    "Canopy.App.Update"
    [ testCase "the session starts by spawning the child at the host's size" $
        snd (initialModel testSettings testSize) @?= [SpawnChild testLaunch testSize],
      testCase "a started child is ready at its first prompt" $ do
        let (m, cs) = run [Spawned (Right c0), FromChild (Output c0 "\ESC]133;A\a> ")]
        cs @?= [feeds "\ESC]133;A\a"]
        m.child @?= Starting (Started c0)
        let (m', _) = continue m [Fed c0 Below [promptStart]]
        m'.child @?= ready,
      testCase "Enter at a prompt sends the input and the child is busy" $ do
        let (m, cs) = run (atPrompt <> keys "1+1" <> [enter])
        filter isSend cs @?= [SendChild c0 "1+1\n"]
        assertBool "the input is committed" (any isCommit cs)
        m.child @?= Busy (sent 0) TypeAhead
        inputs m @?= ["1+1"]
        let (m', _) = continue m [Fed c0 Below [promptStart]]
        m'.child @?= ready,
      testCase "an input submitted while the child is busy waits for its prompt" $ do
        let (m, cs) = run (atPrompt <> keys "a" <> [enter] <> keys "b" <> [enter])
        filter isSend cs @?= [SendChild c0 "a\n"]
        waiting m @?= fromList ["b"]
        let (m', cs') = continue m [Fed c0 Below [promptStart]]
        filter isSend cs' @?= [SendChild c0 "b\n"]
        m'.child @?= Busy (sent 1) TypeAhead
        inputs m' @?= ["a", "b"]
        m'.queued @?= mempty,
      testCase "an input submitted before the first prompt waits for it" $ do
        let (m, cs) = run ([Spawned (Right c0)] <> keys "x" <> [enter])
        filter isSend cs @?= []
        let (_, cs') = continue m [Fed c0 Below [promptStart]]
        filter isSend cs' @?= [SendChild c0 "x\n"],
      testCase "the child's terminal's replies go back to it" $ do
        let (_, cs) = run (atPrompt <> [Fed c0 Below [WritePty "\ESC[?62c", Bell]])
        unmarked cs @?= [SendChild c0 "\ESC[?62c"],
      testCase "each mark up to the output's start moves the watermark, and its end captures from it" $ do
        let (m, cs) = run (atPrompt <> [marks [InputStart]] <> keys "y" <> [enter])
        filter isMark cs @?= [MoveWatermark, MoveWatermark]
        let (m1, cs1) = continue m [marks [OutputStart ""]]
        cs1 @?= [MoveWatermark]
        m1.child @?= Busy (sent 0) {progress = Running} TypeAhead
        let (m2, cs2) = continue m1 [marks [OutputStart "", InputStart, CommandEnd (Just 0) "", CommandEnd (Just 1) ""]]
        cs2 @?= [CaptureOutput (BlockId 0)]
        m2.child @?= Busy (sent 0) {progress = Finished} TypeAhead
        statuses m2 @?= [Just Succeeded]
        let (m3, cs3) = continue m2 [Captured (BlockId 0) (Just (whole "out")), marks [primary]]
        cs3 @?= [CommitLoose, MoveWatermark]
        m3.child @?= ready
        map content (toList (blocks m3.store)) @?= ["out"],
      testCase "a block's status is what the child said" $ do
        let ends code err = statuses (fst (run (atPrompt <> keys "a" <> [enter, marks [OutputStart "", CommandEnd code err]])))
        ends (Just 0) "" @?= [Just Succeeded]
        ends (Just 2) "" @?= [Just Block.Failed]
        ends Nothing "no such name" @?= [Just Block.Failed]
        ends Nothing "" @?= [Just Block.Unknown],
      testCase "a block's status is its profile's recogniser's where the child says none" $ do
        let recogniser out = if "error" `T.isInfixOf` out then Block.Failed else Succeeded
            settings = testSettings {profile = generic {recognise = Just recogniser}}
            started = continue (fst (initialModel settings testSize))
            (m, cs) = started (atPrompt <> keys "a" <> [enter, marks [primary]])
        filter isCapture cs @?= [CaptureOutput (BlockId 0)]
        statuses (fst (continue m [Captured (BlockId 0) (Just (whole "an \ESC[1merror"))])) @?= [Just Block.Failed]
        statuses (fst (continue m [Captured (BlockId 0) (Just (whole "fine"))])) @?= [Just Succeeded]
        let (_, cs') = started (atPrompt <> keys "a" <> [enter, marks [OutputStart "", CommandEnd (Just 0) ""]])
        filter isCapture cs' @?= [CaptureOutput (BlockId 0)],
      testCase "regression 119: a prompt drawn again does not send a queued input" $ do
        let (m, cs) = run (atPrompt <> [marks ranTo] <> typed ["a", "b", "c"])
        filter isSend cs @?= [SendChild c0 "a\n"]
        let (m1, cs1) = continue m [marksAgain [primary, InputStart, primary, InputStart]]
        unmarked cs1 @?= []
        let (m2, cs2) = continue m1 [marks ranTo, marksAgain [primary]]
        filter isSend cs2 @?= [SendChild c0 "b\n"]
        waiting m2 @?= fromList ["c"],
      testCase "regression 123: a lower prompt is a new one, with no other mark" $ do
        -- What bash sends for a comment or a syntax error.
        let (m, _) = run (atPrompt <> [marks ran] <> typed ["# note", "b"])
            (m1, cs1) = continue m [marks [primary]]
        filter isSend cs1 @?= [SendChild c0 "b\n"]
        m1.child @?= Busy (sent 2) TypeAhead
        statuses m1 @?= [Just Succeeded, Just Block.Unknown, Nothing],
      testCase "regression 124: a prompt whose start is marked twice is one prompt" $ do
        for_ ["a", " "] $ \typedFirst -> do
          let (m, cs) = run ([Spawned (Right c0)] <> typed [typedFirst, "b"] <> [marks [primary], marksAgain [primary, InputStart]])
          filter isSend cs @?= [SendChild c0 (encodeUtf8 typedFirst <> "\n")]
          waiting m @?= fromList ["b"]
          filter isSend (snd (continue m [marks [primary]])) @?= [SendChild c0 "b\n"]
        -- A child that never marks its prompt's end has a new one below.
        let (_, cs') = run ([Spawned (Right c0)] <> typed ["a", "b"] <> [marks [primary], marks [primary]])
        filter isSend cs' @?= [SendChild c0 "a\n", SendChild c0 "b\n"],
      testCase "a blank input's prompt needs no other mark" $ do
        let (m, _) = run (atPrompt <> [marks ranTo] <> typed [" ", "b"])
        filter isSend (snd (continue m [marks [primary]])) @?= [SendChild c0 "b\n"],
      testCase "an interrupted input's prompt needs no other mark" $ do
        let (m, _) = run (atPrompt <> [marks ranTo] <> typed ["a"] <> [ctrl 'c'])
        (fst (continue m [marks [primary]])).child @?= ready,
      testCase "regression 120: an unfinished input takes the next line at its continuation prompt" $ do
        let (m, _) = run (atPrompt <> typed ["if x:"] <> [marks more])
        m.child @?= Continuing (sent 0) {unread = 0}
        let (m1, cs1) = continue m (typed ["  y"])
        filter isSend cs1 @?= [SendChild c0 "  y\n"]
        m1.child @?= Busy (sent 0) TypeAhead
        inputs m1 @?= ["if x:\n  y"]
        let (m2, cs2) = continue m1 [marks [primary]]
        m2.child @?= ready
        filter isCapture cs2 @?= [CaptureOutput (BlockId 0)],
      -- Regression 142 (DESIGN.md §6.4): it was printed when it was submitted,
      -- above output that came before it ran.
      testCase "regression 142: a queued input is printed when it is sent, after the block before it" $ do
        let (m, cs) = run (atPrompt <> [marks [InputStart]] <> typed ["a", "b"])
        length (filter isCommit cs) @?= 1
        let (_, cs1) = continue m [marks [OutputStart "", CommandEnd (Just 0) "", primary]]
        map isCommit (filter (\x -> isCommit x || isCapture x || isSend x) cs1) @?= [False, True, False],
      testCase "output that scrolls away is stored, and printed at once unless it may be an echo" $ do
        let gone t = Scrolled c0 (whole t)
            contents x = drop 1 (map content (toList (blocks x.store)))
            (m, _) = run (atPrompt <> [marks (InputStart : ranTo <> [InputStart])] <> typed ["a"])
            (m1, cs1) = continue m [gone "echo"]
        cs1 @?= []
        contents m1 @?= ["echo"]
        -- The output's start says that it was one.
        let (m2, cs2) = continue m1 [marks [OutputStart ""], gone "1", gone "2"]
        cs2 @?= [MoveWatermark, CommitOutput (whole "1"), CommitOutput (whole "2")]
        contents m2 @?= ["1\r\n2"]
        -- An end without one, that it was not.
        let (m3, cs3) = continue m1 [marks [CommandEnd (Just 2) ""]]
        cs3 @?= [CommitOutput (whole "echo"), CaptureOutput (BlockId 1)]
        contents m3 @?= ["echo"]
        -- With no block it is printed, and kept in none.
        let (m4, cs4) = run [Spawned (Right c0), gone "banner"]
        cs4 @?= [CommitOutput (whole "banner")]
        contents m4 @?= [],
      -- Regression 151 (DESIGN.md §7.3): it was held back, and not drawn, until
      -- the prompt after it.
      testCase "regression 151: a queued input's output is shown as it comes from a child that marks only its prompts' starts" $ do
        let (m, _) = run (atPrompt <> typed ["a", "b"])
            (m1, cs1) = continue m [marks [primary], Scrolled c0 (whole "1")]
        filter isSend cs1 @?= [SendChild c0 "b\n"]
        filter isOutput cs1 @?= [CommitOutput (whole "1")]
        showing m1 @?= ToLast,
      -- Regression 152 (DESIGN.md §7.3): it was taken for the prompt's text.
      testCase "regression 152: a job's output that scrolls the prompt away is printed, from a child that marks no prompt's end" $ do
        let gone = Scrolled c0 (whole "1")
            (m, _) = run (atPrompt <> typed ["a"] <> [marks ranTo])
            (m1, cs1) = continue m [gone]
        showing m @?= Hidden
        cs1 @?= [CommitOutput (whole "1")]
        -- The rest is shown, and printed before the next input.
        showing m1 @?= ToCursor
        take 1 (snd (continue m1 [enter])) @?= [CommitLoose]
        -- The next prompt is one again.
        showing (fst (continue m1 [marks [primary]])) @?= Hidden
        -- In an input of several lines it is the next one's block's, if that ran.
        let (m2, cs2) = run (atPrompt <> pasted "a\nb" <> [marks [primary], gone, marks [primary]])
        filter isOutput cs2 @?= [CommitOutput (whole "1")]
        map content (toList (blocks m2.store)) @?= ["", "1"]
        -- One that marks its prompt's end is still drawing it.
        let (m3, _) = run (atPrompt <> [marks [InputStart]] <> typed ["a"] <> [marks ranTo])
        filter isOutput (snd (continue m3 [gone])) @?= [],
      testCase "regression 144: a command's end drawn again with its prompt ends no input" $ do
        -- PS1 is D, A, "$ ", B, and is drawn again before the input is read.
        let (m, cs) = run (atPrompt <> [marks (InputStart : ranTo <> [InputStart])] <> typed ["a", "b"] <> [marksAgain [CommandEnd (Just 0) "", primary, InputStart]])
        filter isSend cs @?= [SendChild c0 "a\n"]
        drop 1 (statuses m) @?= [Nothing],
      testCase "a synchronized-output hold is ended if it lasts" $ do
        let hold begun = Fed c0 Unplaced [RenderHold begun]
            (m, cs) = run (atPrompt <> [hold True])
        unmarked cs @?= [LimitHold 1]
        snd (continue m [HoldExpired 1]) @?= [EndHold]
        snd (continue m [hold False, HoldExpired 1]) @?= []
        snd (continue m [hold False, hold True, HoldExpired 1]) @?= [LimitHold 3],
      testCase "an input queued before a continuation prompt goes out at it" $ do
        let (_, cs) = run (atPrompt <> typed ["if x:", "  y"] <> [marks [PromptStart ContinuationPrompt]])
        filter isSend cs @?= [SendChild c0 "if x:\n", SendChild c0 "  y\n"],
      testCase "regression 120: C-c at a continuation prompt interrupts the child" $ do
        let (m, cs) = run (atPrompt <> typed ["if x:"] <> [marks [PromptStart SecondaryPrompt], ctrl 'c'])
        filter (== InterruptChild c0) cs @?= [InterruptChild c0]
        m.child @?= Busy (sent 0) {unread = 0, endedBy = AnyPrimary} TypeAhead
        (fst (continue m [marks [primary]])).child @?= ready,
      testCase "continuation prompts for lines already sent ask for nothing" $ do
        let (m, _) = run (atPrompt <> pasted "if x:\n  y\n  z" <> typed ["later"] <> [marks [PromptStart SecondaryPrompt, PromptStart SecondaryPrompt]])
        m.child @?= Busy (sent 0) TypeAhead
        waiting m @?= fromList ["later"]
        filter isSend (snd (continue m [marks [PromptStart SecondaryPrompt]])) @?= [SendChild c0 "later\n"],
      testCase "a later line that is unfinished is continued, as a block of its own" $ do
        let (m, _) = run (atPrompt <> pasted "a\nif x:" <> [marks [primary, InputStart, PromptStart SecondaryPrompt]])
        m.child @?= Continuing (sent 1) {unread = 0}
        -- And one after a later line that ran.
        let (m', _) = run (atPrompt <> pasted "a\nb\nif x:" <> [marks (ran <> ran <> [PromptStart SecondaryPrompt])])
        m'.child @?= Continuing (sent 2) {unread = 0},
      testCase "regression 128: the last line of an input is continued after an earlier one was" $ do
        let (m, _) = run (atPrompt <> pasted "a\nfor x\ndo y\ndone\nif z" <> [marks (ran <> more)])
        m.child @?= Continuing (sent 1) {unread = 3}
        -- One drawn again follows no line.
        let (m1, _) = continue m [marksAgain more, marks (more <> ran)]
        m1.child @?= Ready (PromptInfo c0 1 mempty)
        let (m2, _) = continue m1 [marks more]
        m2.child @?= Continuing (sent 2) {unread = 0}
        filter (== InterruptChild c0) (snd (continue m2 [ctrl 'c'])) @?= [InterruptChild c0],
      testCase "regression 130: an input submitted where an earlier one has lines left is counted after them" $ do
        let (m, _) = run (atPrompt <> pasted "a\nfor x\ndo y\ndone\nif z" <> [marks (ran <> more)] <> typed ["later"])
        m.child @?= Busy (sent 1) {unread = 4} TypeAhead
        -- The next line's continuation prompt does not ask for more.
        filter isSend (snd (continue m (typed ["last"] <> [marks more]))) @?= []
        -- The last line of the first input is still known to be unfinished.
        let (m1, _) = continue m [marks (more <> ran <> more)]
        m1.child @?= Continuing (sent 2) {unread = 1}
        filter (== InterruptChild c0) (snd (continue m1 [ctrl 'c'])) @?= [InterruptChild c0],
      testCase "regression 122: a primary prompt's later lines are not continuation prompts" $ do
        -- What bash and zsh send with Ghostty's shell integration.
        let twoLines = [marks [primary], marksAgain [primary], marks more]
            (m, _) = run ([Spawned (Right c0)] <> twoLines <> [marks more])
        m.child @?= ready
        inputs m @?= []
        let (m1, _) = continue m (typed ["a", "b", "c"] <> [marks [OutputStart "", CommandEnd (Just 0) ""]] <> twoLines)
        m1.child @?= Busy (sent 1) TypeAhead
        waiting m1 @?= fromList ["c"]
        -- An input that is unfinished is still continued.
        (fst (continue m (typed ["if x:"] <> [marks more]))).child @?= Continuing (sent 0) {unread = 0},
      testCase "regression 132: an unfinished input is continued by a child that never marks a prompt's end" $ do
        -- What kitty's shell integration sends: A, k=s, C and D, and no B.
        let ranNoEnd = marks ranTo
            moreNoEnd = marks [PromptStart SecondaryPrompt]
            (m, _) = run (atPrompt <> typed ["a", "for", "done", "b"] <> [ranNoEnd])
        m.child @?= Busy (sent 1) TypeAhead
        let (m1, cs1) = continue m [moreNoEnd]
        filter isSend cs1 @?= [SendChild c0 "done\n"]
        inputs m1 @?= ["a", "for\ndone"]
        filter isSend (snd (continue m1 [ranNoEnd])) @?= [SendChild c0 "b\n"]
        -- Also where every input was queued before the first prompt.
        let (_, cs2) = run ([Spawned (Right c0)] <> typed ["a", "for", "done"] <> [marks [primary], ranNoEnd, moreNoEnd])
        filter isSend cs2 @?= map (SendChild c0) ["a\n", "for\n", "done\n"]
        -- And in an input of several lines, whose last C-c must reach.
        let (m3, _) = run (atPrompt <> pasted "a\nfor" <> [ranNoEnd, moreNoEnd])
        m3.child @?= Continuing (sent 1) {unread = 0},
      testCase "regression 133: an input queued after C-d waits for the prompt that answers it" $ do
        let (m, cs) = run (atPrompt <> typed ["a", "if x"] <> [ctrl 'd'] <> typed ["later"] <> [marks (ran <> more)])
        filter isSend cs @?= map (SendChild c0) ["a\n", "if x\n", "\EOT"]
        waiting m @?= fromList ["later"]
        -- It ends the submission, with an error's marks or none, on any row.
        for_ [marks [CommandEnd (Just 2) "", primary], marks [primary], marksAgain [primary]] $ \answer -> do
          let (m1, cs1) = continue m [answer]
          filter isSend cs1 @?= [SendChild c0 "later\n"]
          inputs m1 @?= ["a", "if x", "later"]
        -- A child that ignores it asks again, maybe on the same row.
        for_ [marks more, marksAgain more] $ \answer -> do
          let (m1, cs1) = continue m [answer]
          filter isSend cs1 @?= [SendChild c0 "later\n"]
          inputs m1 @?= ["a", "if x\nlater"]
          m1.child @?= Busy (sent 1) TypeAhead
        -- One that says nothing is interrupted.
        let (m2, cs2) = continue m [ctrl 'c']
        filter (== InterruptChild c0) cs2 @?= [InterruptChild c0]
        waiting m2 @?= mempty,
      testCase "regression 134: an unfinished input is continued on the alternate screen" $ do
        -- Where a killed program left it on, and the row says nothing.
        let (m, _) = run (atPrompt <> [marks ran] <> typed ["for x", "done"])
            (m1, cs1) = continue m [marksUnplaced more]
        filter isSend cs1 @?= [SendChild c0 "done\n"]
        inputs m1 @?= ["", "for x\ndone"]
        -- And the lines of an input of several are counted there.
        let (m2, _) = run (atPrompt <> pasted "# a\n# b\nfor x\ndo y" <> [marksUnplaced (prompted <> prompted <> more <> more)])
        m2.child @?= Continuing (sent 2) {unread = 0},
      testCase "a queued C-d that is not sent holds nothing back" $ do
        let noEnd = FromChild (TermiosChanged c0 cooked {endOfFile = Nothing})
            (_, cs) = run (atPrompt <> [noEnd] <> typed ["if x"] <> typed ["y"] <> [ctrl 'd'] <> typed ["z"] <> [marks [PromptStart SecondaryPrompt], marks [PromptStart SecondaryPrompt]])
        filter isSend cs @?= map (SendChild c0) ["if x\n", "y\n", "z\n"],
      testCase "output is fed a mark at a time, the rest after each report" $ do
        let (m, cs) = run [Spawned (Right c0), FromChild (Output c0 "x\ESC]133;D\aclear")]
        cs @?= [feeds "x\ESC]133;D\a"]
        let (m1, cs1) = continue m [Fed c0 Below []]
        cs1 @?= [feeds "clear"]
        snd (continue m1 [Fed c0 Below []]) @?= [],
      testCase "a child that exits in the middle of a block ends it" $ do
        let (m, cs) = run (atPrompt <> typed ["exit"] <> [FromChild (Ended c0 Nothing)])
        filter isCapture cs @?= [CaptureOutput (BlockId 0)]
        statuses m @?= [Just Block.Unknown],
      testCase "C-c interrupts a busy child and drops what was queued" $ do
        let (m, cs) = run (atPrompt <> keys "a" <> [enter] <> keys "b" <> [enter, ctrl 'c'])
        assertBool "interrupted" (InterruptChild c0 `elem` cs)
        waiting m @?= mempty,
      testCase "regression 116: C-c interrupts a later line of an input of several" $ do
        -- The first line's prompt comes while the second is still to run.
        let (m, _) = run (atPrompt <> pasted "a\nb" <> [Fed c0 Below [promptStart, mark (OutputStart "")]])
        m.child @?= Busy (sent 1) {progress = Running} TypeAhead
        let (m', cs) = continue m [ctrl 'c']
        cs @?= [InterruptChild c0]
        (fst (continue m' [Fed c0 Below [promptStart]])).child @?= ready,
      testCase "C-c at a prompt clears the input and leaves the child alone" $ do
        let (m, cs) = run (atPrompt <> keys "abc" <> [ctrl 'c'])
        assertBool "not interrupted" (InterruptChild c0 `notElem` cs)
        m.child @?= ready,
      testCase "C-d on an empty input sends the child's end-of-file character" $ do
        let (_, cs) = run (atPrompt <> [FromChild (TermiosChanged c0 cooked), ctrl 'd'])
        unmarked cs @?= [SendChild c0 "\EOT"],
      testCase "regression 110: C-d after queued inputs waits for them" $ do
        let (m, cs) = run (atPrompt <> [FromChild (TermiosChanged c0 cooked)] <> keys "a" <> [enter] <> keys "b" <> [enter, ctrl 'd'])
        filter isSend cs @?= [SendChild c0 "a\n"]
        let (m', cs') = continue m [Fed c0 Below [promptStart]]
        filter isSend cs' @?= [SendChild c0 "b\n"]
        let (m'', cs'') = continue m' [Fed c0 Below [promptStart]]
        filter isSend cs'' @?= [SendChild c0 "\EOT"]
        m''.queued @?= mempty
        m''.child @?= ready,
      testCase "C-d with nothing queued goes to a busy child at once" $ do
        let (_, cs) = run (atPrompt <> [FromChild (TermiosChanged c0 cooked)] <> keys "a" <> [enter, ctrl 'd'])
        filter isSend cs @?= [SendChild c0 "a\n", SendChild c0 "\EOT"],
      testCase "regression 115: C-d before the child's settings are known reaches it" $ do
        let (_, cs) = run [Spawned (Right c0), ctrl 'd']
        cs @?= [SendChild c0 "\EOT"]
        let (_, cs') = run [Spawned (Right c0), FromChild (TermiosChanged c0 cooked {endOfFile = Nothing}), ctrl 'd']
        cs' @?= [],
      testCase "regression 111: a size the host does not say keeps the one before" $ do
        let (m, cs) = run (atPrompt <> [HostResized (Size 0 0 0 0)])
        unmarked cs @?= []
        m.hostSize @?= testSize
        snd (continue m [HostResized (Size 100 0 0 0)]) @?= [ResizeChild c0 (Size 100 24 0 0)],
      testCase "a host resize resizes the child" $ do
        let sz = Size 100 30 0 0
            (m, cs) = run (atPrompt <> [HostResized sz])
        unmarked cs @?= [ResizeChild c0 sz]
        m.hostSize @?= sz
        snd (continue m [HostInput (millis 9) (Resize sz)]) @?= [],
      testCase "Up on an empty input asks the history" $ do
        let (_, cs) = run (atPrompt <> [HostInput (millis 9) (Key (keyEvent (key ArrowUp)))])
        case unmarked cs of
          [AskHistory q] -> q.skip @?= 0
          other -> assertFailure ("asked " <> show other),
      testCase "a child's exit ends the session" $ do
        let st = Just (Process.Exited (ExitFailure 3))
            (m, _) = run (atPrompt <> [FromChild (Ended c0 st)])
        m.child @?= Exited (ExitedWith st)
        assertBool "done" m.done
        view m (noChildFrame noPalette) @?= Nothing,
      testCase "a child that cannot start ends the session, saying why" $ do
        let e = SpawnError {program = "nope", directory = "/", errno = 2, reason = "No such file or directory"}
            (m, cs) = run [Spawned (Left e)]
        m.child @?= Exited (NeverStarted e)
        assertBool "done" m.done
        assertBool "said why" (any isCommit cs),
      testCase "an old child's events are dropped" $ do
        let (m, cs) = run (atPrompt <> [FromChild (Output (ChildId 7) "x"), FromChild (Ended (ChildId 7) Nothing)])
        unmarked cs @?= []
        m.child @?= ready,
      testCase "the host going away ends the session" $
        assertBool "done" (fst (run [HostGone])).done
    ]
  where
    c0 = ChildId 0
    atPrompt = [Spawned (Right c0), Fed c0 Below [promptStart]]
    isSend = \case
      SendChild _ _ -> True
      _ -> False
    isCommit = \case
      CommitDocs _ -> True
      _ -> False
    isOutput = \case
      CommitOutput _ -> True
      _ -> False
    isMark = (== MoveWatermark)
    unmarked = filter (`notElem` [MoveWatermark, CommitLoose])
    feeds bs = FeedTerminal c0 (Slice bs Nothing)
    whole bs = Piece {vt = bs, wraps = False, continues = False}
    waiting m = fmap (\case QueuedInput t _ -> t; QueuedEnd -> "C-d") m.queued
    noPalette = fromMaybe (error "a palette is 256 colours") (paletteFromList (replicate 256 (Rgb 0 0 0)))
    isCapture = \case
      CaptureOutput _ -> True
      _ -> False
    ready = Ready (PromptInfo c0 0 mempty)
    primary = PromptStart PrimaryPrompt
    -- The marks of a command that ran, up to the next prompt, and to its end.
    ranTo = [OutputStart "", CommandEnd (Just 0) "", primary]
    ran = ranTo <> [InputStart]
    -- A continuation prompt's.
    more = [PromptStart SecondaryPrompt, InputStart]
    mark s = SemanticPrompt (PromptMark s (Point 0 0))
    marks = Fed c0 Below . map mark
    -- Marks no lower than the watermark: a prompt drawn where it was.
    marksAgain = Fed c0 NotBelow . map mark
    -- Marks on the alternate screen.
    marksUnplaced = Fed c0 Unplaced . map mark
    -- A primary prompt's.
    prompted = [primary, InputStart]
    -- Each input typed and entered.
    typed = concatMap (\t -> keys t <> [enter])
    -- A submission of one line, of the block with this number.
    sent b = Submission {childId = c0, block = BlockId b, progress = Sent, unread = 1, endedBy = NewPrompt, unshown = mempty}
    inputs m = map (.input) (toList (blocks m.store))
    statuses m = map (.status) (toList (blocks m.store))

-- | The model after events from the start, and the commands they made.
run :: [Event] -> (Model, [Command])
run = continue (fst (initialModel testSettings testSize))

-- | The model after more events, and the commands they made.
continue :: Model -> [Event] -> (Model, [Command])
continue m0 = foldl' (\(m, cs) e -> second (cs <>) (update e m)) (m0, [])

-- | A session's settings, for tests.
testSettings :: Settings
testSettings = Settings {profile = generic, launch = testLaunch, plugins = defaultPlugins, theme = defaultTheme, widthMode = Clusters}

-- | The child a test session runs.
testLaunch :: Launch
testLaunch = Launch {program = "canopy-fake-repl", arguments = [], environment = [], directory = "/", sideChannel = False}

-- | The host's size in a test session.
testSize :: Size
testSize = Size 80 24 0 0

-- | A primary prompt's start, as the child's terminal reports it.
promptStart :: TerminalEvent
promptStart = SemanticPrompt (PromptMark (PromptStart PrimaryPrompt) (Point 0 0))

-- | A text typed a character at a time.
keys :: Text -> [Event]
keys = map (HostInput (millis 1) . Key . keyEvent . key . Char) . toString

-- | Enter pressed.
enter :: Event
enter = HostInput (millis 2) (Key (keyEvent (key Enter)))

-- | A text pasted at once, and entered.
pasted :: Text -> [Event]
pasted t = [HostInput (millis 1) (Paste t), enter]

-- | A character pressed with Ctrl.
ctrl :: Char -> Event
ctrl ch = HostInput (millis 9) (Key (keyEvent (withCtrl (key (Char ch)))))

-- | A new terminal's settings.
cooked :: Termios
cooked = Termios {canonical = True, echo = True, echoNewline = False, signals = True, interrupt = Just 3, endOfFile = Just 4}
