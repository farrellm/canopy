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
import Canopy.Profile (Profile (..), Setup (..))
import Canopy.Profile.Builtin (generic)
import Canopy.Session.Block (Block (..), BlockId (..), BlockStatus (Succeeded), Piece (..), content)
import Canopy.Session.Block qualified as Block
import Canopy.Session.Echo (EchoPolicy (NoEcho))
import Canopy.Session.Frame (Slice (..))
import Canopy.Session.Store (blocks)
import Canopy.Session.Submit (SubmitStyle (..))
import Data.Text qualified as T
import Ghostty.Effectful.Color (Rgb (..), paletteFromList)
import Ghostty.Effectful.Event (PromptKind (..), PromptMark (..), PromptStep (..), TerminalEvent (..))
import Ghostty.Effectful.Point (Point (..))
import System.Exit (ExitCode (..))
import System.Posix.Process qualified as Process
import Tendril.Editor (HistoryQuery (..), defaultPlugins, millis)
import Tendril.Editor.View (defaultTheme)
import Tendril.Keymap (Key (..), key, withCtrl)
import Tendril.Render.Doc (Doc (..), Inline (..), Line (..))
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
        m.child @?= Starting (Started c0 guessing)
        let (m', _) = continue m [Fed c0 Below [promptStart]]
        m'.child @?= ready,
      testCase "Enter at a prompt sends the input and the child is busy" $ do
        let (m, cs) = run (atPrompt <> keys "1+1" <> [enter])
        filter isSend cs @?= [SendChild c0 "1+1\r"]
        assertBool "the input is committed" (any isCommit cs)
        m.child @?= Busy (sent 0) TypeAhead
        inputs m @?= ["1+1"]
        let (m', _) = continue m [Fed c0 Below [promptStart]]
        m'.child @?= ready,
      testCase "an input submitted while the child is busy waits for its prompt" $ do
        let (m, cs) = run (atPrompt <> keys "a" <> [enter] <> keys "b" <> [enter])
        filter isSend cs @?= [SendChild c0 "a\r"]
        waiting m @?= fromList ["b"]
        let (m', cs') = continue m [Fed c0 Below [promptStart]]
        filter isSend cs' @?= [SendChild c0 "b\r"]
        m'.child @?= Busy (sent 1) TypeAhead
        inputs m' @?= ["a", "b"]
        m'.queued @?= mempty,
      testCase "an input submitted before the first prompt waits for it" $ do
        let (m, cs) = run ([Spawned (Right c0)] <> keys "x" <> [enter])
        filter isSend cs @?= []
        let (_, cs') = continue m [Fed c0 Below [promptStart]]
        filter isSend cs' @?= [SendChild c0 "x\r"],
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
        filter isSend cs @?= [SendChild c0 "a\r"]
        let (m1, cs1) = continue m [marksAgain [primary, InputStart, primary, InputStart]]
        unmarked cs1 @?= []
        let (m2, cs2) = continue m1 [marks ranTo, marksAgain [primary]]
        filter isSend cs2 @?= [SendChild c0 "b\r"]
        waiting m2 @?= fromList ["c"],
      testCase "regression 123: a lower prompt is a new one, with no other mark" $ do
        -- What bash sends for a comment or a syntax error.
        let (m, _) = run (atPrompt <> [marks ran] <> typed ["# note", "b"])
            (m1, cs1) = continue m [marks [primary]]
        filter isSend cs1 @?= [SendChild c0 "b\r"]
        m1.child @?= Busy (sent 2) TypeAhead
        statuses m1 @?= [Just Succeeded, Just Block.Unknown, Nothing],
      testCase "regression 124: a prompt whose start is marked twice is one prompt" $ do
        for_ ["a", " "] $ \typedFirst -> do
          let (m, cs) = run ([Spawned (Right c0)] <> typed [typedFirst, "b"] <> [marks [primary], marksAgain [primary, InputStart]])
          filter isSend cs @?= [SendChild c0 (encodeUtf8 typedFirst <> "\r")]
          waiting m @?= fromList ["b"]
          filter isSend (snd (continue m [marks [primary]])) @?= [SendChild c0 "b\r"]
        -- A child that never marks its prompt's end has a new one below, which
        -- is known once it goes quiet, and from then on at once.
        let (m', _) = run ([Spawned (Right c0)] <> typed ["a", "b", "c"] <> [marks [primary], marks [primary]])
            (m'', cs') = continue m' [quiet m']
        filter isSend cs' @?= [SendChild c0 "b\r"]
        filter isSend (snd (continue m'' [marks [primary]])) @?= [SendChild c0 "c\r"],
      -- Regression 157 (DESIGN.md §6.4): it went out at the prompt after the
      -- first line, and its block had the second one's output and status.
      testCase "regression 157: an input queued behind one of several lines waits for them all" $ do
        let (m, cs) = run (atPrompt <> [marks [InputStart]] <> pasted "a\nb" <> typed ["later"] <> [marks ran])
        filter isSend cs @?= [SendChild c0 "a\rb\r"]
        waiting m @?= fromList ["later"]
        let (m1, cs1) = continue m [marks [OutputStart "", CommandEnd (Just 1) "", primary]]
        filter isSend cs1 @?= [SendChild c0 "later\r"]
        let (m2, _) = continue m1 [marks ranTo]
        inputs m2 @?= ["a\nb", "", "later"]
        statuses m2 @?= [Just Succeeded, Just Block.Failed, Just Succeeded]
        -- One submitted at the prompt between them waits too.
        let (m3, cs3) = run (atPrompt <> pasted "a\nb" <> [marks ran] <> typed ["c"])
        filter isSend cs3 @?= [SendChild c0 "a\rb\r"]
        waiting m3 @?= fromList ["c"],
      testCase "an input queued behind lines that no prompt answers goes out once the child is quiet" $ do
        -- Its continuation prompts are not marked, so the count is wrong.
        let (m, cs) = run (atPrompt <> pasted "for x\ndo y\ndone" <> typed ["later"] <> [marks ran])
        length (filter isSend cs) @?= 1
        let (m1, cs1) = continue m [quiet m]
        filter isSend cs1 @?= [SendChild c0 "later\r"]
        -- The count is forgotten with it.
        (fst (continue m1 [marks ran])).child @?= ready,
      -- Regression 158 (DESIGN.md §6.4): the count was dropped, so the last
      -- input's output was in no block.
      testCase "regression 158: an input sent where earlier lines are unread leaves them counted" $ do
        let (m, _) = run (atPrompt <> pasted "a\nb" <> [marks [primary]])
            (m1, cs1) = continue m ([quiet m] <> typed ["c"])
        filter isSend cs1 @?= [SendChild c0 "c\r"]
        let (m2, _) = continue m1 [marks [primary], marks [primary]]
        inputs m2 @?= ["a\nb", "c", ""]
        m2.child @?= ready
        -- They do not hold back an unfinished input, if a program took them.
        let (m3, _) = continue m1 [marks more]
        inputs m3 @?= ["a\nb", "c"]
        m3.child @?= Continuing (sent 1) {unread = 0, ahead = 1},
      -- Regression 159 (DESIGN.md §7.3): bash with Ghostty's integration marks a
      -- prompt's start twice, the second below the input's echo, and until its
      -- first prompt's end nothing said that it was one prompt.
      testCase "regression 159: inputs queued before the first prompt go out one at a time" $ do
        let (m, cs) = run ([Spawned (Right c0)] <> typed ["a", "b"] <> [marks [primary], marks [primary]])
        filter isSend cs @?= [SendChild c0 "a\r"]
        let (m1, cs1) = continue m [marks [InputStart], quiet m]
        filter isSend cs1 @?= []
        filter isSend (snd (continue m1 [marks ranTo])) @?= [SendChild c0 "b\r"]
        -- A child that sends no end says so by its output.
        filter isSend (snd (continue m [marks ranTo])) @?= [SendChild c0 "b\r"],
      -- Regression 165 (DESIGN.md §6.4): the child was quiet already, so no
      -- timer was set again and it waited until C-c.
      testCase "regression 165: an input queued behind lines sent at a first prompt goes out once the child is quiet" $ do
        let (m, cs) = run ([Spawned (Right c0)] <> pasted "a\nb" <> typed ["c"] <> [marks [primary], marks [primary], marks [primary]])
        filter isSend cs @?= [SendChild c0 "a\rb\r"]
        filter isSend (snd (continue m [quiet m])) @?= [SendChild c0 "c\r"],
      -- Regression 166 (DESIGN.md §6.4): it went out at the first continuation
      -- prompt, as more of the input whose lines were still unread.
      testCase "regression 166: an input queued behind a later line that is continued waits for the lines after it" $ do
        let (m, cs) = run (atPrompt <> pasted "a\nfor x\ndo y\ndone" <> typed ["later"] <> [marks (ran <> more)])
        length (filter isSend cs) @?= 1
        waiting m @?= fromList ["later"]
        let (m1, cs1) = continue m [marks more, marks ran]
        filter isSend cs1 @?= [SendChild c0 "later\r"]
        inputs m1 @?= ["a\nfor x\ndo y\ndone", "", "later"]
        -- What is entered there goes behind it.
        waiting (fst (continue m (typed ["last"]))) @?= fromList ["later", "last"]
        -- A child that asks for more, and is quiet, gets it.
        filter isSend (snd (continue m [quiet m])) @?= [SendChild c0 "later\r"],
      -- Regressions 160 and 162 (DESIGN.md §6.4): queued, it waited until C-c;
      -- entered after the C-d, it went out at once, as more of what that ended.
      testCase "regressions 160 and 162: a C-d answered with no mark holds the next input until the child is quiet" $ do
        let (m, cs) = run (atPrompt <> typed ["if x"] <> [marks more] <> [ctrl 'd'] <> typed ["later"])
        filter isSend cs @?= [SendChild c0 "if x\r", SendChild c0 "\EOT"]
        waiting m @?= fromList ["later"]
        let (m1, cs1) = continue m [Fed c0 Unplaced []]
        filter isSend cs1 @?= []
        let (m2, cs2) = continue m1 [quiet m1]
        filter isSend cs2 @?= [SendChild c0 "later\r"]
        inputs m2 @?= ["if x\nlater"]
        -- One that answers with a primary prompt has it as an input of its own.
        let (m3, cs3) = continue m [marks [primary]]
        filter isSend cs3 @?= [SendChild c0 "later\r"]
        inputs m3 @?= ["if x", "later"]
        -- The quiet is that of the timer set last.
        filter isSend (snd (continue m1 [quiet m])) @?= [],
      -- Regression 161 (DESIGN.md §6.2): it was not interrupted.
      testCase "regression 161: C-c at a prompt with lines left to read interrupts the child" $ do
        let (m, _) = run (atPrompt <> pasted "a\nb" <> typed ["later"] <> [marks [primary]])
            (m1, cs1) = continue m [ctrl 'c']
        filter (== InterruptChild c0) cs1 @?= [InterruptChild c0]
        waiting m1 @?= mempty
        -- The line that it may be running is counted until the next prompt.
        m1.child @?= Ready (PromptInfo c0 1 mempty mempty False)
        (fst (continue m1 [marks [InputStart, primary]])).child @?= ready,
      testCase "an input is a paste while the child's line editor takes one" $ do
        let raw = FromChild (TermiosChanged c0 rawNow)
            sends evs = filter isSend (snd (run (atPrompt <> [PasteMode c0 True] <> evs)))
        sends (raw : pasted "a\nb") @?= [PasteToChild c0 "a\nb"]
        sends (raw : [enter]) @?= [SendChild c0 "\r"]
        sends (raw : PasteMode c0 False : typed ["a"]) @?= [SendChild c0 "a\r"]
        -- The mode was left on by a program that was killed.
        sends (FromChild (TermiosChanged c0 cooked) : typed ["a"]) @?= [SendChild c0 "a\r"]
        -- It is one line for the child to read.
        let (m, _) = run (atPrompt <> [PasteMode c0 True, raw] <> pasted "a\nb" <> [marks ran])
        m.child @?= ready,
      testCase "a profile's inputs go out in its style" $ do
        let with style = runAs generic {submit = style} (atPrompt <> pasted "a\nb")
        filter isSend (snd (with Channel)) @?= [SubmitToChild c0 "a\nb"]
        let (m, cs) = with (Wrapped ":{" ":}")
        filter isSend cs @?= [SendChild c0 ":{\ra\rb\r:}\r"]
        -- More of it is inside what is around it.
        let (_, cs1) = continue m ([marks (more <> more <> more <> more)] <> pasted "c\nd")
        filter isSend cs1 @?= [SendChild c0 "c\rd\r"],
      testCase "a program that stops in the middle of a row is typed to" $ do
        let (m, cs) = continueWatched running [Fed c0 Unplaced []]
        cs @?= [WatchQuiet m.quiets]
        snd (continue m [quiet m]) @?= [LookAt c0]
        focus m @?= TypeAhead
        let (m1, _) = continue m [Looked c0 (Just cooked) True False]
        focus m1 @?= ToProgram Visible
        -- What is typed is no input: it is printed by its echo alone.
        let (m2, cs2) = continue m1 (typed ["bob"])
        cs2 @?= [SendChild c0 "bob\r"]
        inputs m2 @?= ["a"]
        m2.queued @?= mempty
        -- C-d is for it as well.
        filter isSend (snd (continue m1 [ctrl 'd'])) @?= [SendChild c0 "\EOT"]
        -- Its output is looked at at once, and a row that ends is no question.
        let (m3, cs3) = continue m2 [Fed c0 Unplaced []]
        cs3 @?= [LookAt c0]
        focus (fst (continue m3 [Looked c0 (Just cooked) False False])) @?= TypeAhead
        -- And its end is.
        focus (fst (continue m3 [marks [CommandEnd (Just 0) ""]])) @?= TypeAhead,
      testCase "a password is masked, and is in no history, input or later line" $ do
        let (m, cs) = continue running (asksPassword : keys "s3cret")
        focus m @?= ToProgram Masked
        cs @?= []
        shown m @?= ["hidden> ******"]
        snd (continue m [enter]) @?= [SendChild c0 "s3cret\r"]
        -- The program gives up on it.
        let (m1, _) = continue m [Looked c0 (Just cooked) False False]
        shown m1 @?= ["> "]
        let (m2, cs2) = continue m [marks [CommandEnd (Just 1) "", primary], enter]
        filter isSend cs2 @?= [SendChild c0 "\r"]
        shown m2 @?= ["> "]
        -- What was typed before it asked is the user's still.
        shown (fst (continue running (keys "ls" <> [asksPassword, Looked c0 (Just cooked) False False]))) @?= ["> ls"],
      -- Regression 174 (DESIGN.md §6.4): bash's @read -s@ echoes nothing of Enter,
      -- so no output had the child looked at again, and what was typed ahead
      -- of a silent command was taken for more of the password.
      testCase "regression 174: a program that takes a password and writes nothing is looked at again" $
        for_ [keys "s3cret" <> [enter], [ctrl 'd']] $ \answered -> do
          let (m, _) = continue running [asksPassword]
              (m1, cs) = continueWatched m answered
          filter (== WatchQuiet m1.quiets) cs @?= [WatchQuiet m1.quiets]
          snd (continue m1 [quiet m1]) @?= [LookAt c0]
          focus (fst (continue m1 [quiet m1, Looked c0 (Just cooked) False False])) @?= TypeAhead,
      -- Regression 163 (DESIGN.md §6.4): with no match to show, the search drew
      -- the input itself.
      testCase "regression 163: a history search opened over a password does not show it" $ do
        let (m, _) = continue running (asksPassword : keys "s3cret" <> [ctrl 'r'])
        shown m @?= ["hidden> ******", "history search: "],
      -- Regression 164 (DESIGN.md §6.4): undo brought it back, in the open.
      testCase "regression 164: a password that was deleted or is being quoted into is dropped too" $
        for_ [replicate 6 (HostInput (millis 3) (Key (keyEvent (key Backspace)))), [ctrl 'q']] $ \before -> do
          let (m, _) = continue running (asksPassword : keys "s3cret" <> before <> [marks [CommandEnd (Just 1) "", primary]])
          shown m @?= ["> "]
          shown (fst (continue m [ctrl '_'])) @?= ["> "],
      -- Regression 170 (DESIGN.md §6.4): a yank brought it back, in the open,
      -- and Enter then put it in the history.
      testCase "regression 170: a password that was killed or copied cannot be yanked once the program stops asking" $
        for_ [([ctrl 'u'], [ctrl 'y'], 6), ([ctrl 'a', ctrl 'k'], [ctrl 'y'], 6), ([ctrl ' ', ctrl 'a', ctrl 'w'], [ctrl 'y'], 6), ([ctrl ' ', ctrl 'a', ctrl 'x'] <> keys "rsa", ctrl 'x' : keys "ria", 12)] $ \(kills, yanks, stars) ->
          for_ [[], keys "right" <> [enter]] $ \entered -> do
            let (m, _) = continue running (asksPassword : keys "s3cret" <> kills)
                (m1, _) = continue m (entered <> [marks [CommandEnd (Just 1) "", primary]])
            -- It can be while the program asks; a copy leaves the text there too.
            shown (fst (continue m yanks)) @?= ["hidden> " <> T.replicate stars "*"]
            shown (fst (continue m1 yanks)) @?= ["> "],
      testCase "what was killed before a password was asked for can be yanked after it" $ do
        let (m, _) = continue running (keys "ls" <> [ctrl 'u', asksPassword] <> keys "s3cret" <> [ctrl 'u', marks [CommandEnd (Just 1) "", primary], ctrl 'y'])
        shown m @?= ["> ls"],
      -- Regression 167 (DESIGN.md §6.4): it was typed, or queued as an input, in
      -- the open. A shell may mark its command's end and never its start.
      testCase "regression 167: a password is masked in a shell that marks no output's start" $ do
        let (started, _) = sudoUnmarked
        focus (fst (continue started [asksPassword])) @?= ToProgram Masked
        focus (fst (continue started (toggle <> [asksPassword]))) @?= ToProgram Masked,
      -- Regression 169 (DESIGN.md §6.4): one that draws a star for each key
      -- reads keys, so it passed for the shell's line editor, in the open.
      testCase "regression 169: so is one that reads keys, if it has the terminal in the shell's place" $ do
        let asks = Looked c0 (Just rawNow) True
            (started, cs) = sudoUnmarked
        filter (== NotePrompt c0) cs @?= [NotePrompt c0, NotePrompt c0]
        focus (fst (continue started [asks True])) @?= ToProgram Masked
        focus (fst (continue started (toggle <> [asks True]))) @?= ToProgram Masked
        -- The line editor's own.
        focus (fst (continue started [asks False])) @?= TypeAhead,
      -- Regression 168 (DESIGN.md §6.4): the timer of the output before the
      -- prompt rang after the next input was sent, before the child had read it.
      testCase "regression 168: a quiet timer set before an input was sent says nothing of it" $ do
        let (m, _) = run (atPrompt <> [marks [InputStart]] <> typed ["a"] <> [Fed c0 Unplaced []])
            (m1, _) = continue m ([marks [primary, InputStart]] <> typed ["b"])
        snd (continue m1 [quiet m]) @?= [],
      testCase "a key says where what is typed goes, until the submission ends" $ do
        let looked set midRow = Looked c0 (Just set) midRow False
            silent = cooked {echo = False}
            (m, cs) = continue running toggle
        cs @?= [LookAt c0]
        let (m1, _) = continue m [looked cooked False]
        focus m1 @?= ToProgram Visible
        shown m1 @?= ["input> "]
        -- And back, whatever the program writes, but for a password.
        let (m2, _) = continue m1 (toggle <> [looked cooked True])
        focus m2 @?= TypeAhead
        focus (fst (continue m2 [looked silent True])) @?= ToProgram Masked
        -- One that reads keys itself, echo off, can be typed ahead of as well.
        let (m3, _) = continue running ([looked silent True] <> toggle <> [looked silent True])
        focus m3 @?= TypeAhead
        focus (fst (continue m3 [looked cooked False, looked silent True])) @?= ToProgram Masked
        -- At a prompt it does nothing.
        snd (run (atPrompt <> toggle)) @?= [CommitLoose, MoveWatermark],
      testCase "a shell at a prompt that it does not mark is not a program that asks" $ do
        let (m, _) = run (atPrompt <> [marks ran] <> typed ["for x"] <> [Looked c0 (Just rawNow) True False])
        focus m @?= TypeAhead,
      testCase "a blank input's prompt needs no other mark" $ do
        let (m, _) = run (atPrompt <> [marks ranTo] <> typed [" ", "b"])
        filter isSend (snd (continue m [marks [primary]])) @?= [SendChild c0 "b\r"],
      testCase "an interrupted input's prompt needs no other mark" $ do
        let (m, _) = run (atPrompt <> [marks ranTo] <> typed ["a"] <> [ctrl 'c'])
        (fst (continue m [marks [primary]])).child @?= ready,
      testCase "regression 120: an unfinished input takes the next line at its continuation prompt" $ do
        let (m, _) = run (atPrompt <> typed ["if x:"] <> [marks more])
        m.child @?= Continuing (sent 0) {unread = 0}
        let (m1, cs1) = continue m (typed ["  y"])
        filter isSend cs1 @?= [SendChild c0 "  y\r"]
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
        filter isSend cs1 @?= [SendChild c0 "b\r"]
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
        filter isSend cs @?= [SendChild c0 "a\r"]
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
        filter isSend cs @?= [SendChild c0 "if x:\r", SendChild c0 "  y\r"],
      testCase "regression 120: C-c at a continuation prompt interrupts the child" $ do
        let (m, cs) = run (atPrompt <> typed ["if x:"] <> [marks [PromptStart SecondaryPrompt], ctrl 'c'])
        filter (== InterruptChild c0) cs @?= [InterruptChild c0]
        m.child @?= Busy (sent 0) {unread = 0, endedBy = AnyPrimary} TypeAhead
        (fst (continue m [marks [primary]])).child @?= ready,
      testCase "continuation prompts for lines already sent ask for nothing" $ do
        let (m, _) = run (atPrompt <> pasted "if x:\n  y\n  z" <> typed ["later"] <> [marks [PromptStart SecondaryPrompt, PromptStart SecondaryPrompt]])
        m.child @?= Busy (sent 0) TypeAhead
        waiting m @?= fromList ["later"]
        filter isSend (snd (continue m [marks [PromptStart SecondaryPrompt]])) @?= [SendChild c0 "later\r"],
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
        m1.child @?= Ready (PromptInfo c0 1 mempty mempty False)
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
        filter isSend cs1 @?= [SendChild c0 "done\r"]
        inputs m1 @?= ["a", "for\ndone"]
        filter isSend (snd (continue m1 [ranNoEnd])) @?= [SendChild c0 "b\r"]
        -- Also where every input was queued before the first prompt.
        let (_, cs2) = run ([Spawned (Right c0)] <> typed ["a", "for", "done"] <> [marks [primary], ranNoEnd, moreNoEnd])
        filter isSend cs2 @?= map (SendChild c0) ["a\r", "for\r", "done\r"]
        -- And in an input of several lines, whose last C-c must reach.
        let (m3, _) = run (atPrompt <> pasted "a\nfor" <> [ranNoEnd, moreNoEnd])
        m3.child @?= Continuing (sent 1) {unread = 0},
      testCase "regression 133: an input queued after C-d waits for the prompt that answers it" $ do
        let (m, cs) = run (atPrompt <> typed ["a", "if x"] <> [ctrl 'd'] <> typed ["later"] <> [marks (ran <> more)])
        filter isSend cs @?= map (SendChild c0) ["a\r", "if x\r", "\EOT"]
        waiting m @?= fromList ["later"]
        -- It ends the submission, with an error's marks or none, on any row.
        for_ [marks [CommandEnd (Just 2) "", primary], marks [primary], marksAgain [primary]] $ \answer -> do
          let (m1, cs1) = continue m [answer]
          filter isSend cs1 @?= [SendChild c0 "later\r"]
          inputs m1 @?= ["a", "if x", "later"]
        -- A child that ignores it asks again, maybe on the same row.
        for_ [marks more, marksAgain more] $ \answer -> do
          let (m1, cs1) = continue m [answer]
          filter isSend cs1 @?= [SendChild c0 "later\r"]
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
        filter isSend cs1 @?= [SendChild c0 "done\r"]
        inputs m1 @?= ["", "for x\ndone"]
        -- And the lines of an input of several are counted there.
        let (m2, _) = run (atPrompt <> pasted "# a\n# b\nfor x\ndo y" <> [marksUnplaced (prompted <> prompted <> more <> more)])
        m2.child @?= Continuing (sent 2) {unread = 0},
      testCase "a queued C-d that is not sent holds nothing back" $ do
        let noEnd = FromChild (TermiosChanged c0 cooked {endOfFile = Nothing})
            (_, cs) = run (atPrompt <> [noEnd] <> typed ["if x"] <> typed ["y"] <> [ctrl 'd'] <> typed ["z"] <> [marks [PromptStart SecondaryPrompt], marks [PromptStart SecondaryPrompt]])
        filter isSend cs @?= map (SendChild c0) ["if x\r", "y\r", "z\r"],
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
        filter isSend cs @?= [SendChild c0 "a\r"]
        let (m', cs') = continue m [Fed c0 Below [promptStart]]
        filter isSend cs' @?= [SendChild c0 "b\r"]
        let (m'', cs'') = continue m' [Fed c0 Below [promptStart]]
        filter isSend cs'' @?= [SendChild c0 "\EOT"]
        m''.queued @?= mempty
        m''.child @?= ready,
      testCase "C-d with nothing queued goes to a busy child at once" $ do
        let (_, cs) = run (atPrompt <> [FromChild (TermiosChanged c0 cooked)] <> keys "a" <> [enter, ctrl 'd'])
        filter isSend cs @?= [SendChild c0 "a\r", SendChild c0 "\EOT"],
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
      testCase "a child is set up once its line editor has the terminal, and is quiet" $ do
        let (m, cs) = setUpWith [Spawned (Right c0), FromChild (Output c0 "loading")]
        filter isSend cs @?= []
        let (m1, cs1) = continue m [Fed c0 Unplaced [], Quiet 1]
        cs1 @?= [LookAt c0]
        -- It still loads, on a cooked terminal.
        snd (continue m1 [Looked c0 (Just cooked) True False]) @?= []
        let (m2, cs2) = continue m1 [Looked c0 (Just rawNow) True False]
        cs2 @?= [CommitAbovePrompt, LimitSetup c0 5, SendChild c0 "one\rtwo\r"]
        showing m2 @?= Hidden
        -- Nothing of it is printed, and what is queued goes out at the prompt.
        let (m3, cs3) = continue m2 (keys "a" <> [enter] <> [Scrolled c0 (whole "echo"), Fed c0 Below [promptStart]])
        filter (\c -> isOutput c || c == CommitLoose) cs3 @?= []
        filter isSend cs3 @?= [SendChild c0 "a\r"]
        -- It is over, so its limit says nothing.
        snd (continue m3 [SetupOverdue c0]) @?= [],
      testCase "what a setup wrote is shown if it fails, and if the child exits" $ do
        let (m, _) = setUpWith [Spawned (Right c0), Fed c0 Unplaced [], Quiet 1, Looked c0 (Just rawNow) True False, Scrolled c0 (whole "echo")]
            (m1, cs1) = continue m [SetupOverdue c0]
        take 2 cs1 @?= [CommitOutput (whole "echo"), CommitLoose]
        assertBool "said so" (any isCommit cs1)
        m1.child @?= Starting (Started c0 guessing)
        -- A late prompt is a prompt.
        (fst (continue m1 [Fed c0 Below [promptStart]])).child @?= ready
        take 2 (snd (continue m [FromChild (Ended c0 Nothing)])) @?= [CommitOutput (whole "echo"), CommitLoose],
      testCase "an input that the profile refuses is neither sent nor queued, and the program's is its own" $ do
        let refusing = generic {refuse = \t -> "no" <$ guard (t == "bad")}
            go = runAs refusing
            (m, cs) = go (atPrompt <> typed ["bad"])
        filter isSend cs @?= []
        m.child @?= ready
        assertBool "said so" (any isCommit cs)
        let (m1, _) = continue m (typed ["a", "bad"])
        waiting m1 @?= mempty
        let (_, cs2) = continue m1 (marks [InputStart, OutputStart ""] : Looked c0 (Just cooked) True False : typed ["bad"])
        filter isSend cs2 @?= [SendChild c0 "bad\r"],
      testCase "regression 196: an input that the profile refuses is not queued before the child has started" $ do
        let (m, cs) = runAs generic {refuse = \t -> "no" <$ guard (t == "bad")} (typed ["bad"])
        waiting m @?= mempty
        assertBool "said so" (any isCommit cs)
        filter isSend (snd (continue m atPrompt)) @?= [],
      testCase "C-d closes the side channel of a child at its prompt, and is the program's only if it reads" $ do
        let d = [ctrl 'd']
            (_, cs) = onSideChannel (atPrompt <> d)
        cs `endsWith` [EndSubmissions c0]
        let (m1, cs1) = onSideChannel (atPrompt <> typed ["a"] <> d)
        filter (`elem` [SubmitToChild c0 "a", SendChild c0 "\EOT", EndSubmissions c0]) cs1 @?= [SubmitToChild c0 "a"]
        waiting m1 @?= fromList ["C-d"]
        let (m2, cs2) = continue m1 (typed ["late"] <> [marks [OutputStart "", CommandEnd (Just 0) "", primary]])
        cs2 `endsWith` [EndSubmissions c0]
        waiting m2 @?= mempty
        let (_, cs3) = onSideChannel (atPrompt <> typed ["a"] <> [marks [InputStart, OutputStart ""], Looked c0 (Just cooked) True False] <> d)
        filter isSend cs3 @?= [SubmitToChild c0 "a", SendChild c0 "\EOT"]
        -- An unfinished input's too.
        let (_, cs4) = onSideChannel (atPrompt <> [marks [InputStart]] <> typed ["a"] <> [marks more] <> d)
        filter (== EndSubmissions c0) cs4 @?= [EndSubmissions c0],
      testCase "regression 191: C-c at the prompt interrupts a child whose side channel is closed" $ do
        let interrupts = filter (== InterruptChild c0) . snd . onSideChannel
        interrupts (atPrompt <> [ctrl 'd', ctrl 'c']) @?= [InterruptChild c0]
        interrupts (atPrompt <> typed ["a"] <> [ctrl 'd', marks [OutputStart "", CommandEnd (Just 0) "", primary], ctrl 'c']) @?= [InterruptChild c0]
        interrupts (atPrompt <> [ctrl 'c']) @?= [],
      testCase "regression 198: nothing is sent on a side channel that is closed" $ do
        let submits made = [t | SubmitToChild _ t <- made]
            (m, cs) = onSideChannel (atPrompt <> [ctrl 'd'] <> typed ["a"])
        submits cs @?= []
        m.child @?= Exiting c0 guessing
        assertBool "said so" (any isCommit (snd (continue m (typed ["a"]))))
        -- Nor before the first prompt, nor what was queued behind the end.
        submits (snd (onSideChannel ([Spawned (Right c0), ctrl 'd'] <> typed ["a"] <> [marks [primary]]))) @?= []
        let (m1, cs1) = onSideChannel (atPrompt <> [marks [InputStart]] <> typed ["a"] <> [ctrl 'd'] <> typed ["late"] <> [marks more])
        submits cs1 @?= ["a"]
        filter (== EndSubmissions c0) cs1 @?= [EndSubmissions c0]
        waiting m1 @?= mempty
        -- The unfinished input's block has ended.
        m1.child @?= Exiting c0 guessing
        statuses m1 @?= [Just Block.Unknown],
      -- Regression 200 (DESIGN.md §6.4, §7.2): stack asks which main module to
      -- load, and the answer was queued for a prompt that waited for it.
      testCase "regression 200: what runs before the first prompt is typed to if it asks" $ do
        let asks set = [Fed c0 Unplaced [], Looked c0 (Just set) True False]
            spawned = Spawned (Right c0)
            starts = [runAs generic [spawned], setUpWith [spawned]]
        for_ starts $ \(m0, _) -> do
          let (m, _) = continue m0 [Fed c0 Unplaced []]
          snd (continue m [quiet m]) @?= [LookAt c0]
          let (m1, _) = continue m [quiet m, Looked c0 (Just cooked) True False]
          focus m1 @?= ToProgram Visible
          let (m2, cs2) = continueWatched m1 (typed ["1"])
          cs2 @?= [SendChild c0 "1\r", WatchQuiet m2.quiets]
          m2.queued @?= mempty
          filter isSend (snd (continue m1 [ctrl 'd'])) @?= [SendChild c0 "\EOT"]
          -- A password, and a row that ends; and the user says otherwise.
          focus (fst (continue m0 (asks cooked {echo = False}))) @?= ToProgram Masked
          focus (fst (continue m1 [Looked c0 (Just cooked) False False])) @?= TypeAhead
          focus (fst (continue m1 (toggle <> asks cooked))) @?= TypeAhead
          -- Its own line editor at a prompt with no mark is not a program.
          focus (fst (continue m0 (asks rawNow))) @?= TypeAhead
          -- The first prompt ends it.
          (fst (continue m1 [marks [primary]])).child @?= ready
        -- A look made while it still writes does not have the setup typed.
        let (m, _) = setUpWith ([spawned, Fed c0 Unplaced [], Quiet 1] <> asks cooked)
        filter isSend (snd (continue m (asks rawNow))) @?= []
        let (m1, _) = continue m [Fed c0 Unplaced []]
        filter isSend (snd (continue m1 [quiet m1, Looked c0 (Just rawNow) True False])) @?= [SendChild c0 "one\rtwo\r"],
      -- Regression 201 (DESIGN.md §6.4, §7.5): an exit handler's question was
      -- never answered.
      testCase "regression 201: what runs after the side channel is closed is typed to if it asks" $ do
        let (m, _) = onSideChannel (atPrompt <> [marks [InputStart], ctrl 'd', marks [OutputStart ""]])
            (m1, cs1) = continue m [quiet m, Looked c0 (Just cooked) True False]
        cs1 @?= [LookAt c0]
        focus m1 @?= ToProgram Visible
        filter isSend (snd (continue m1 (typed ["yes"] <> [ctrl 'd']))) @?= [SendChild c0 "yes\r", SendChild c0 "\EOT"]
        filter (== InterruptChild c0) (snd (continue m1 [ctrl 'c'])) @?= [InterruptChild c0]
        focus (fst (continue m toggle)) @?= TypeAhead
        focus (fst (continue m (toggle <> [Looked c0 (Just cooked) False False]))) @?= ToProgram Visible
        -- The channel is closed once.
        snd (continue m [ctrl 'd']) @?= [],
      testCase "the host going away ends the session" $
        assertBool "done" (fst (run [HostGone])).done
    ]
  where
    c0 = ChildId 0
    rawNow = cooked {canonical = False, echo = False}
    -- From the start, with a child that is to be set up.
    setUpWith = runAs generic {setup = Just Setup {typing = "one" :| ["two"], within = 5}}
    -- From the start, with a child that has a side channel.
    onSideChannel = continue (fst (initialModel testSettings {profile = generic {submit = Channel, echoes = NoEcho}, launch = testLaunch {sideChannel = True}} testSize))
    endsWith cs end = drop (length cs - length end) cs @?= end
    -- A child that is running its first input.
    running = fst (run (atPrompt <> [marks [InputStart]] <> typed ["a"] <> [marks [OutputStart ""]]))
    -- A command run by a shell that marks no output's start.
    sudoUnmarked = run (atPrompt <> [marks [InputStart]] <> typed ["a"] <> [marks [CommandEnd (Just 0) "", primary, InputStart]] <> typed ["sudo"])
    asksPassword = Looked c0 (Just cooked {echo = False}) True False
    toggle = ctrl 'x' : keys "o"
    focus m = inputFocus m.child
    -- The quiet timer that was set last rings.
    quiet m = Quiet m.quiets
    shown m = maybe [] (map (\l -> mconcat [t | Run _ t <- l.inlines]) . (.lines)) (view m (noChildFrame noPalette))
    atPrompt = [Spawned (Right c0), Fed c0 Below [promptStart]]
    isSend = \case
      SendChild _ _ -> True
      PasteToChild _ _ -> True
      SubmitToChild _ _ -> True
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
    ready = Ready (PromptInfo c0 0 mempty mempty False)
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
    sent b = Submission {childId = c0, block = BlockId b, progress = Sent, unread = 1, ahead = 0, promptSeen = False, redrawn = False, endedBy = NewPrompt, unshown = mempty, chosen = Nothing}
    inputs m = map (.input) (toList (blocks m.store))
    statuses m = map (.status) (toList (blocks m.store))

-- | The model after events from the start, and the commands they made.
run :: [Event] -> (Model, [Command])
run = runAs generic

-- | The same, with this profile.
runAs :: Profile -> [Event] -> (Model, [Command])
runAs p = continue (fst (initialModel testSettings {profile = p} testSize))

-- | The model after more events, and the commands they made, but for those of
-- the quiet timer, which most output sets.
continue :: Model -> [Event] -> (Model, [Command])
continue m0 = second (filter (not . isWatch)) . continueWatched m0
  where
    isWatch = \case
      WatchQuiet _ -> True
      _ -> False

-- | 'continue', with those too.
continueWatched :: Model -> [Event] -> (Model, [Command])
continueWatched m0 = foldl' (\(m, cs) e -> second (cs <>) (update e m)) (m0, [])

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
