-- | The whole loop (DESIGN.md §11.4): 'eventLoop' over a scripted host, a
-- scripted child and a real libghostty terminal, so 'update', the commands'
-- interpreter and the child's terminal emulator run together with no
-- thread and no pseudo-terminal.
module Test.Canopy.App.Run (tests) where

import Canopy.App.Event (Event)
import Canopy.App.Host (Drawn (..))
import Canopy.App.Model (ChildState (..), ExitStatus (..), Model (..), Settings (..))
import Canopy.Child (Sent (..), Step (..))
import Canopy.Child.Model (Termios (..))
import Canopy.Profile (Profile (..))
import Canopy.Profile.Builtin (generic)
import Canopy.Session.Block (Block (..), BlockStatus (..), content)
import Canopy.Session.Store (blocks)
import Data.ByteString qualified as BS
import Data.Text qualified as T
import System.Exit (ExitCode (..))
import System.Posix.Process qualified as Process
import Test.Canopy.App.Support (chunks, ended, outputStart, playWith, prompt)
import Test.Canopy.App.Update (cooked, ctrl, enter, keys, pasted, testSettings, testSize)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))

tests :: TestTree
tests =
  testGroup
    "Canopy.App.Run"
    [ testCase "a session: a prompt, an input, its output, the next prompt, C-d" $ do
        (m, drawn) <-
          play
            [ Change cooked,
              Write prompt,
              Expect (Sent "1+1\r"),
              Write (replied "1+1" "=> 1+1" prompt),
              Expect (Sent "\EOT"),
              Exit (Process.Exited ExitSuccess)
            ]
            [keys "1+1" <> [enter], [ctrl 'd']]
        m.child @?= Exited (ExitedWith (Just (Process.Exited ExitSuccess)))
        assertBool "done" m.done
        assertBool "the input was committed" (any isCommitted drawn)
        viaNonEmpty last drawn @?= Just (Live Nothing)
        stored m @?= [("1+1", "=> 1+1", Just Succeeded)],
      testCase "blocks are the same wherever the output is split" $ do
        let reply = "a\r\n" <> outputStart <> "one\r\n\r\n  two  \r\n" <> ended "0" <> prompt
            failing = "b\r\n" <> "\ESC]133;C\ESC\\\ESC[31mred\ESC[0m, no line end" <> "\ESC]133;D;1\ESC\\" <> prompt
            expected = [("a", "one\r\n\r\n  two  ", Just Succeeded), ("b", "\ESC[0m\ESC[38;5;1mred\ESC[0m, no line end", Just Failed)]
        for_ [1 .. BS.length reply] $ \n -> do
          (m, _) <- play (session [chunks n reply, chunks n failing]) [keys "a" <> [enter], keys "b" <> [enter]]
          (n, stored m) @?= (n, expected),
      -- In the same write as the block's end, so only the cut at the mark
      -- keeps them apart.
      testCase "a finished block is unchanged by a later clear, a reset and pruning" $
        for_ [("clear", "\ESC[H\ESC[2J\ESC[3J"), ("reset", "\ESCc"), ("pruning", BS.concat (replicate 20000 "later\r\n"))] $ \(name, later) -> do
          m <- output [outputStart <> "kept\r\n" <> ended "0" <> later <> prompt]
          (name :: Text, contents m) @?= (name, ["kept"])
          -- The next block's output is found all the same.
          (m', _) <-
            play
              (session [[outputStart <> "kept\r\n" <> ended "0" <> later <> prompt], [outputStart <> "next\r\n" <> ended "0" <> prompt]])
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
      testCase "a block that clears the screen and writes past where it started is what it wrote after" $
        for_ ["\ESC[H\ESC[2J", "\ESC[H\ESC[J", "\ESC[H\ESC[2J\ESC[3J"] $ \clear -> do
          m <- output ["1\r\n2\r\n" <> outputStart <> "before\r\n" <> clear <> "a\r\nb\r\nc\r\nd\r\ne\r\nf\r\n" <> ended "0" <> prompt]
          contents m @?= ["a\r\nb\r\nc\r\nd\r\ne\r\nf"],
      -- What it wrote over them is lost: they are printed already.
      testCase "a block that moves the cursor above its start has no earlier block's rows" $ do
        (m, _) <-
          play
            (session [[replied "a" "one\r\ntwo\r\nthree\r\nfour\r\nfive\r\nsix" prompt], ["b\r\n" <> outputStart <> "\ESC[6;1Hx\r\n" <> ended "0" <> prompt], ["c\r\n" <> outputStart <> "kept\ESC[K\r\n\ESC[6;1Hx\r\n" <> ended "0" <> prompt]])
            [keys "a" <> [enter], keys "b" <> [enter], keys "c" <> [enter]]
        drop 1 (contents m) @?= ["", "kept"],
      testCase "a block longer than the child's scrollback is captured and printed whole" $
        for_ [[flood], chunks 4096 flood] $ \writes -> do
          (m, drawn) <- play (session [[outputStart] <> writes <> [ended "0" <> prompt]]) [keys "a" <> [enter]]
          contents m @?= [floodLines]
          -- Printed a piece at a time, each a whole number of rows.
          BS.intercalate "\r\n" [p | Printed p <- drawn] @?= floodLines
          assertBool "in pieces" (length [() | Printed _ <- drawn] > 1),
      testCase "a line longer than the screen is stored as one line" $ do
        let long = BS.replicate 5000 0x78
        m <- output [outputStart <> "a\r\n" <> long <> "\r\nb\r\n" <> ended "0" <> prompt]
        contents m @?= ["a\r\n" <> long <> "\r\nb"],
      -- Regression 149 (DESIGN.md §7.3): what came after the clear was on the
      -- line that had scrolled away.
      testCase "regression 149: a clear ends a line that scrolled away in part" $
        for_ ["\ESC[H\ESC[2J", "\ESC[H\ESC[J", "\ESCc"] $ \clear -> do
          m <- output [outputStart <> BS.replicate 5000 0x78 <> clear <> "done\r\n" <> ended "0" <> prompt]
          map (BS.takeEnd 7) (contents m) @?= ["x\r\ndone"],
      testCase "regression 150: a line that scrolls away in parts is printed whole, and whole lines before it at once" $ do
        let long = BS.replicate 40000 0x78
        (m, drawn) <- play (session [chunks 4096 (outputStart <> flood <> long <> "\r\nb\r\n" <> ended "0" <> prompt)]) [keys "a" <> [enter]]
        contents m @?= [floodLines <> "\r\n" <> long <> "\r\nb"]
        let out = [p | Printed p <- drawn]
        BS.intercalate "\r\n" out @?= floodLines <> "\r\n" <> long <> "\r\nb"
        [BS.length p | p <- out, "xx" `BS.isInfixOf` p, "line" `BS.isInfixOf` p] @?= [],
      testCase "a line that nothing will continue is printed as it is, in order" $ do
        let long = BS.replicate 5000 0x78
            whole ds = BS.intercalate "|" [p | Printed p <- ds]
        for_ ["\ESC[H\ESC[2J", "\ESC[H\ESC[J", "\ESCc"] $ \clear -> do
          (_, drawn) <- play (session [[outputStart <> long <> clear <> "done\r\n" <> ended "0" <> prompt]]) [keys "a" <> [enter]]
          let (xs, rest) = BS.span (== 0x78) (whole drawn)
          rest @?= "|done"
          assertBool "most of it had scrolled away" (BS.length xs > 2000)
        -- The child ends in it.
        (_, ended') <- play [Write prompt, Expect (Sent "a\r"), Write (outputStart <> long), Exit (Process.Exited ExitSuccess)] [keys "a" <> [enter]]
        whole ended' @?= long
        viaNonEmpty last ended' @?= Just (Live Nothing),
      testCase "a profile's recogniser reads the whole of a long block" $ do
        let recogniser out = if "line 1\r\n" `T.isPrefixOf` out && "line 40000" `T.isSuffixOf` out then Succeeded else Failed
        (m, _) <- playWith testSettings {profile = generic {recognise = Just recogniser}} testSize (session [[outputStart <> flood <> "\ESC]133;D\a" <> prompt]]) [keys "a" <> [enter]]
        map (.status) (toList (blocks m.store)) @?= [Just Succeeded],
      -- An echo of more rows than the screen has scrolls away.
      testCase "a long input's echo is no part of its output" $ do
        let input = T.intercalate "\n" (replicate 60 "x")
            echo = BS.concat (replicate 60 "x\r\n")
        (m, drawn) <-
          play
            [Write prompt, Expect (Sent "a\r"), Write (replied "a" "one" prompt), Expect (Sent (encodeUtf8 (T.replace "\n" "\r" input) <> "\r")), Write (echo <> outputStart <> "two\r\n" <> ended "0" <> prompt)]
            [keys "a" <> [enter], pasted input]
        contents m @?= ["one", "two"]
        [p | Printed p <- drawn] @?= ["one", "two"],
      testCase "what is written before the first prompt, and beside one, is printed and in no block" $ do
        (m, drawn) <-
          play
            [Write ("banner\r\n\r\n" <> prompt), Write "a thread's\r\n", Expect (Sent "a\r"), Write (replied "a" "one" prompt)]
            [keys "a" <> [enter]]
        contents m @?= ["one"]
        [p | Printed p <- drawn] @?= ["banner\r\n", "a thread's", "one"],
      testCase "a program that marks nothing has its output printed when it exits" $ do
        (m, drawn) <- play [Write "one\r\ntwo\r\n", Exit (Process.Exited ExitSuccess)] []
        contents m @?= []
        [p | Printed p <- drawn] @?= ["one\r\ntwo"],
      -- Regression 143 (DESIGN.md §7.3): such a prompt is at the watermark's
      -- row or above it, and was taken for the old one, drawn again.
      testCase "regression 143: a prompt after a clear is a new one, from a program that marks only prompts" $
        for_ ["\ESC[H\ESC[J", "\ESC[H\ESC[2J", "\ESC[A\ESC[A\ESC[Jdone"] $ \clears -> do
          (m, _) <-
            play
              [ Write (prompt <> "sh\r\n" <> outputStart <> "1\r\n2\r\n3\r\n" <> prompt),
                Expect (Sent "a\r"),
                Write ("a\r\n" <> clears <> prompt),
                Expect (Sent "b\r")
              ]
              [[], keys "a" <> [enter] <> keys "b" <> [enter]]
          m.queued @?= mempty,
      testCase "a prompt erased to be drawn again is the old one" $ do
        (m, _) <-
          play
            [ Write prompt,
              Expect (Sent "a\r"),
              Write (replied "a" "one" prompt),
              Expect (Sent "b\r"),
              Write ("\r\ESC[J" <> prompt)
            ]
            [keys "a" <> [enter] <> keys "b" <> [enter] <> keys "c" <> [enter]]
        length m.queued @?= 1,
      -- Regression 144 (DESIGN.md §7.3): its mark ended the input's block,
      -- with the last command's status, and sent the next one early.
      testCase "regression 144: a prompt that holds a command's end, drawn again, sends one queued input" $ do
        let ps1 = "\ESC]133;D;3\a\ESC]133;A\a$ \ESC]133;B\a"
        (m, _) <-
          play
            [Write ps1, Expect (Sent "a\r"), Write ("\r" <> ps1), Write ("a\r\none\r\n" <> ps1), Expect (Sent "b\r")]
            [keys "a" <> [enter] <> keys "b" <> [enter]]
        stored m @?= [("a", "a\r\none", Just Failed), ("b", "", Nothing)],
      testCase "a full-screen program's marks do not move the watermark" $ do
        m <- output [outputStart <> "kept\r\n\ESC[?1049h\ESC]133;C\afull\ESC[?1049l" <> ended "0" <> prompt]
        contents m @?= ["kept"],
      testCase "a full-screen program's screen is no block's output" $ do
        (m, _) <- play [Write prompt, Expect (Sent "a\r"), Write (outputStart <> "\ESC[?1049h\r\nfull"), Exit (Process.Exited ExitSuccess)] [keys "a" <> [enter]]
        contents m @?= [""],
      -- Until M3.8, such a child's output starts with its echo of the input.
      testCase "a child that marks only its prompts has its blocks end at the next" $ do
        m <- output ["a\r\nout\r\n" <> prompt]
        stored m @?= [("a", "a\r\nout", Just Unknown)],
      testCase "regression 122: a prompt of two lines is one prompt" $ do
        let two = "\ESC]133;A;redraw=last\a\ESC]133;P;k=i\a~/dir\r\r\n\ESC]133;P;k=s\a$ \ESC]133;B\a"
        (m, _) <- play [Write two, Expect (Sent "a\r"), Write (replied "a" "out" two)] [keys "a" <> [enter]]
        stored m @?= [("a", "out", Just Succeeded)],
      -- The queued input goes out only at the new prompt, also where that is on
      -- the screen's last row, as the old one was.
      testCase "regression 123: a new prompt is told from one drawn again by its row" $
        for_ ["", BS.concat (replicate 40 "\r\n")] $ \down -> do
          let again = "\r" <> prompt
          (m, _) <-
            play
              [ Write (down <> prompt),
                Expect (Sent "a\r"),
                Write (replied "a" "out" prompt),
                Expect (Sent "# note\r"),
                Write (again <> again <> "# note\r\n" <> prompt),
                Expect (Sent "b\r"),
                Write (replied "b" "more" prompt)
              ]
              [keys "a" <> [enter] <> keys "# note" <> [enter] <> keys "b" <> [enter]]
          stored m @?= [("a", "out", Just Succeeded), ("# note", "# note", Just Unknown), ("b", "more", Just Succeeded)],
      testCase "regression 131: a prompt on the alternate screen, left on by a killed program, is a new one" $ do
        (m, _) <-
          play
            [ Write prompt,
              Expect (Sent "a\r"),
              Write ("a\r\n" <> outputStart <> "\ESC[?1049h" <> ended "137" <> prompt),
              Expect (Sent "# note\r"),
              Write ("# note\r\n" <> prompt),
              Expect (Sent "b\r"),
              Write ("b\r\n" <> outputStart <> ended "0" <> prompt)
            ]
            [keys "a" <> [enter] <> keys "# note" <> [enter] <> keys "b" <> [enter]]
        m.queued @?= mempty
        map (.status) (toList (blocks m.store)) @?= [Just Failed, Just Unknown, Just Succeeded],
      testCase "regression 124: inputs typed before a prompt marked twice go out one at a time" $ do
        let twice = "\ESC]133;A;redraw=last\a\ESC]133;P;k=i\a$ \ESC]133;B\a"
            ran input out = Write (replied input out twice)
        (m, _) <- play [Write twice, Expect (Sent "a\r"), ran "a" "one", Expect (Sent "b\r"), ran "b" "two"] [keys "a" <> [enter] <> keys "b" <> [enter]]
        stored m @?= [("a", "one", Just Succeeded), ("b", "two", Just Succeeded)],
      -- As bash does: the start marked before its line editor takes the
      -- terminal over, so an input sent at it is echoed, and the prompt is
      -- drawn a row lower.
      testCase "regression 125: an input echoed inside a prompt marked twice does not end it" $ do
        (m, _) <-
          play
            [ Write (twiceStart <> twiceRest),
              Expect (Sent "a\r"),
              Write (replied "a" "one" twiceStart),
              Expect (Sent "b\r"),
              Write "b\r\n",
              ranTwice "b" "two",
              Expect (Sent "c\r"),
              Write "c\r\n",
              ranTwice "c" "three"
            ]
            [keys "a" <> [enter] <> keys "b" <> [enter] <> keys "c" <> [enter]]
        stored m @?= [("a", "one", Just Succeeded), ("b", "two", Just Succeeded), ("c", "three", Just Succeeded)],
      testCase "regression 126: a primary prompt's last line drawn again asks for nothing" $ do
        let two = "\ESC]133;A\a~/dir\r\n" <> lastLine
            lastLine = "\ESC]133;P;k=s\a$ \ESC]133;B\a"
        (m, _) <-
          play
            [ Write two,
              Expect (Sent "a\r"),
              Write ("\r" <> lastLine <> replied "a" "one" two),
              Expect (Sent "b\r"),
              Write (replied "b" "two" two)
            ]
            [keys "a" <> [enter] <> keys "b" <> [enter]]
        stored m @?= [("a", "one", Just Succeeded), ("b", "two", Just Succeeded)],
      -- As kitty's bash integration does, which never marks a prompt's end.
      testCase "regression 132: an unfinished input is continued by a child that never marks a prompt's end" $ do
        let start = "\ESC]133;D;0\a\ESC]133;A\a$ "
            more = "\ESC]133;A;k=s\a> "
        (m, _) <-
          play
            [ Write start,
              Expect (Sent "a\r"),
              Write ("a\r\n" <> outputStart <> "one\r\n" <> start),
              Expect (Sent "for\r"),
              Write ("for\r\n" <> more),
              Expect (Sent "done\r"),
              Write ("done\r\n" <> outputStart <> "two\r\n" <> start)
            ]
            [keys "a" <> [enter] <> keys "for" <> [enter] <> keys "done" <> [enter]]
        stored m @?= [("a", "one", Just Succeeded), ("for\ndone", "two", Just Succeeded)],
      testCase "regression 127: each line of an input has its output, from a child that marks only its prompts" $ do
        (m, _) <-
          play
            [Write prompt, Expect (Sent "a\rb\r"), Write ("a\r\none\r\n" <> prompt <> "b\r\ntwo\r\n" <> prompt)]
            [pasted "a\nb"]
        stored m @?= [("a\nb", "a\r\none", Just Unknown), ("", "b\r\ntwo", Just Unknown)]
        -- A shell marks the end of a syntax error, and not its start.
        (m', _) <-
          play
            [Write prompt, Expect (Sent "a\r)\r"), Write (replied "a" "one" prompt <> ")\r\nerror\r\n" <> ended "2" <> prompt)]
            [pasted "a\n)"]
        stored m' @?= [("a\n)", "one", Just Succeeded), ("", ")\r\nerror", Just Failed)],
      -- Its rows scrolled away before the prompt that says it ran.
      testCase "regression 148: a later line's block has the start of long output" $ do
        let out = BS.intercalate "\r\n" ["line " <> show i | i <- [1 .. 60 :: Int]]
            first' = "a\r\none\r\n" <> prompt <> "b\r\n" <> out <> "\r\n"
        for_ [[Write (first' <> prompt)], [Write first', Exit (Process.Exited ExitSuccess)]] $ \ends -> do
          (m, drawn) <- play ([Write prompt, Expect (Sent "a\rb\r")] <> ends) [pasted "a\nb"]
          contents m @?= ["a\r\none", "b\r\n" <> out]
          BS.intercalate "\r\n" [p | Printed p <- drawn] @?= "a\r\none\r\nb\r\n" <> out,
      testCase "regression 129: a later line that the child exits in has its output, from a child that marks only its prompts" $ do
        (m, _) <-
          play
            [Write prompt, Expect (Sent "a\rexit\r"), Write ("a\r\none\r\n" <> prompt <> "exit\r\nbye\r\n"), Exit (Process.Exited ExitSuccess)]
            [pasted "a\nexit"]
        stored m @?= [("a\nexit", "a\r\none", Just Unknown), ("", "exit\r\nbye", Just Unknown)],
      testCase "regression 157: an input queued behind one of several lines has its own output and status" $ do
        (m, _) <-
          play
            [ Write prompt,
              Expect (Sent "a\rb\r"),
              Write (replied "a" "one" prompt),
              Write ("b\r\n" <> outputStart <> "two\r\n" <> ended "1" <> prompt),
              Expect (Sent "later\r"),
              Write (replied "later" "three" prompt)
            ]
            [pasted "a\nb" <> keys "later" <> [enter]]
        stored m @?= [("a\nb", "one", Just Succeeded), ("", "two", Just Failed), ("later", "three", Just Succeeded)],
      -- As zsh does, which asks whether to list its completions.
      testCase "regression 160: an input queued after a C-d that is answered with no mark goes out once the child is quiet" $ do
        let more = "\ESC]133;A;k=s\a> \ESC]133;B\a"
        (m, _) <-
          play
            [Write prompt, Expect (Sent "if x\r"), Write ("if x\r\n" <> more), Expect (Sent "\EOT"), Write "\r\nlist all? ", Expect (Sent "later\r")]
            [keys "if x" <> [enter], [ctrl 'd'] <> keys "later" <> [enter], []]
        m.queued @?= mempty,
      -- Regression 159 (DESIGN.md §7.3): regression 125's transcript, with the
      -- inputs entered before the first prompt.
      testCase "regression 159: inputs entered before a first prompt marked twice have their own output" $ do
        (m, _) <-
          play
            [Expect (Sent "\EOT"), Write twiceStart, Expect (Sent "a\r"), Write "a\r\n", ranTwice "a" "one", Expect (Sent "b\r"), Write "b\r\n", ranTwice "b" "two"]
            -- The C-d has the script wait until the inputs are entered.
            [[ctrl 'd'] <> keys "a" <> [enter] <> keys "b" <> [enter]]
        stored m @?= [("a", "one", Just Succeeded), ("b", "two", Just Succeeded)],
      -- Regression 172 (DESIGN.md §7.3): the watermark moved to the continuation
      -- prompt while it was not yet known whose the start before it was.
      testCase "regression 172: output before a continued line is kept, from a child that marks only its prompts' starts" $ do
        let start = "\ESC]133;A\a$ "
        (m, _) <-
          play
            [Expect (Sent "\EOT"), Write start, Expect (Sent "a\rfor\r"), Write ("a\r\none\r\n" <> start <> "for\r\n\ESC]133;A;k=s\a> ")]
            [[ctrl 'd'] <> pasted "a\nfor", []]
        assertBool "in the block" (any ("one" `BS.isInfixOf`) (contents m)),
      -- Regression 173 (DESIGN.md §6.2): the C-c forgot the line, so its output
      -- was printed nowhere and in no block.
      testCase "regression 173: a later line that is interrupted keeps its output, from a child that marks only its prompts' starts" $ do
        let start = "\ESC]133;A\a$ "
        (m, drawn) <-
          play
            [Write start, Expect (Sent "a\rb\r"), Write ("a\r\none\r\n" <> start <> "b\r\ntwo\r\n"), Expect Interrupted, Write ("^C\r\n" <> start)]
            [pasted "a\nb", [ctrl 'c']]
        assertBool "in a block" (any ("two" `BS.isInfixOf`) (contents m))
        assertBool "printed" (any ("two" `BS.isInfixOf`) [p | Printed p <- drawn]),
      testCase "a program reads a line in the middle of a block" $ do
        (m, _) <-
          play
            [ Change cooked,
              Write prompt,
              Expect (Sent "ask\r"),
              Write ("ask\r\n" <> outputStart <> "Name? "),
              Expect (Sent "bob\r"),
              Write ("bob\r\nhello bob\r\n" <> ended "0" <> prompt)
            ]
            [keys "ask" <> [enter], [], keys "bob" <> [enter]]
        stored m @?= [("ask", "Name? bob\r\nhello bob", Just Succeeded)],
      testCase "a password is sent to the program that asks, and is drawn nowhere" $ do
        (m, drawn) <-
          play
            [ Change cooked,
              Write prompt,
              Expect (Sent "sudo\r"),
              Write ("sudo\r\n" <> outputStart <> "Password: "),
              Change cooked {echo = False},
              Expect (Sent "s3cret\r"),
              Change cooked,
              Write ("\r\nok\r\n" <> ended "0" <> prompt)
            ]
            [keys "sudo" <> [enter], [], keys "s3cret", [enter]]
        stored m @?= [("sudo", "Password: \r\nok", Just Succeeded)]
        assertBool "masked" ("******" `T.isInfixOf` show drawn)
        assertBool "not drawn" (not ("s3c" `T.isInfixOf` show drawn)),
      testCase "an input is pasted while the child's line editor takes pastes" $ do
        (m, _) <-
          play
            [ Write ("\ESC[?2004h" <> prompt),
              Expect (Sent "\ESC[200~a\nb\ESC[201~\r"),
              Write ("a\r\nb\r\n\ESC[?2004l" <> outputStart <> "one\r\n" <> ended "0" <> prompt),
              Expect (Sent "c\r")
            ]
            [pasted "a\nb", keys "c" <> [enter]]
        map (\(i, _, _) -> i) (stored m) @?= ["a\nb", "c"],
      testCase "a block the child exits in keeps its output" $ do
        (m, _) <- play [Write prompt, Expect (Sent "a\r"), Write (outputStart <> "bye\r\n"), Exit (Process.Exited ExitSuccess)] [keys "a" <> [enter]]
        stored m @?= [("a", "bye", Just Unknown)]
    ]
  where
    isCommitted = \case
      Committed _ -> True
      Live _ -> False
      Printed _ -> False
    stored m = map (\b -> (b.input, content b, b.status)) (toList (blocks m.store))
    contents m = map content (toList (blocks m.store))
    -- An input's echo, its output of whole lines, and what is drawn next.
    replied input out next = input <> "\r\n" <> outputStart <> out <> "\r\n" <> ended "0" <> next
    -- A prompt whose start is marked twice, as bash's is, and what is written
    -- of an input between the two.
    twiceStart = "\ESC]133;A\a"
    twiceRest = "\ESC]133;P;k=i\a$ \ESC]133;B\a"
    ranTwice input out = Write (twiceRest <> replied input out twiceStart)
    -- One input, @a@, and what the child writes for it.
    output ws = fst <$> play (session [ws]) [keys "a" <> [enter]]
    -- A prompt, then for each input what the child writes. The host's events
    -- run out before the child exits, which ends the loop.
    session replies =
      Write prompt : concat [Expect (Sent (input <> "\r")) : map Write ws | (input, ws) <- zip ["a", "b", "c"] replies]
    floodLines = BS.intercalate "\r\n" ["line " <> show i | i <- [1 .. 40000 :: Int]]
    flood = floodLines <> "\r\n"

-- | Run a whole session against a scripted child and host: the model it ends
-- with, and what was drawn.
play :: [Step] -> [[Event]] -> IO (Model, [Drawn])
play = playWith testSettings testSize
