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
import Canopy.Profile (Profile (..), Setup (..))
import Canopy.Profile.Builtin (generic)
import Canopy.Session.Block (Block (..), BlockStatus (..), content)
import Canopy.Session.Echo (EchoPolicy (..))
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
          BS.intercalate "\r\n" (printedOf drawn) @?= floodLines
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
        let out = printedOf drawn
        BS.intercalate "\r\n" out @?= floodLines <> "\r\n" <> long <> "\r\nb"
        [BS.length p | p <- out, "xx" `BS.isInfixOf` p, "line" `BS.isInfixOf` p] @?= [],
      testCase "a line that nothing will continue is printed as it is, in order" $ do
        let long = BS.replicate 5000 0x78
            whole ds = BS.intercalate "|" (printedOf ds)
        for_ ["\ESC[H\ESC[2J", "\ESC[H\ESC[J", "\ESCc"] $ \clear -> do
          (_, drawn) <- play (session [[outputStart <> long <> clear <> "done\r\n" <> ended "0" <> prompt]]) [keys "a" <> [enter]]
          let (xs, rest) = BS.span (== 0x78) (whole drawn)
          rest @?= "|done"
          assertBool "most of it had scrolled away" (BS.length xs > 2000)
        -- The child ends in it.
        (_, ended') <- play [Write prompt, Expect (Sent "a\r"), Write (outputStart <> long), Exit (Process.Exited ExitSuccess)] [keys "a" <> [enter]]
        whole ended' @?= long
        viaNonEmpty last ended' @?= Just (Live Nothing),
      testCase "a setup is not shown, what came before it is, and it is if it fails" $ do
        let p = generic {setup = Just Setup {typing = "marks on" :| [], within = 5}}
            start = [Change raw, Write "banner\r\nloading\r\nstock> ", Expect (Sent "marks on\r")]
            echoed' = "marks on\r\n"
        -- The first empty burst rings the quiet timer, whose look finds the
        -- terminal raw, and the second the setup's.
        (m, drawn) <- playAs p (start <> [Write (echoed' <> prompt), Expect (Sent "a\r"), Write (replied "a" "one" prompt)]) [[], keys "a" <> [enter]]
        stored m @?= [("a", "one", Just Succeeded)]
        printedOf drawn @?= ["banner\r\nloading", "one"]
        (_, drawn') <- playAs p (start <> [Write echoed']) [[], []]
        printedOf drawn' @?= ["banner\r\nloading", "stock> marks on"]
        notices "setup did not work" drawn' @?= 1,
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
        printedOf drawn @?= ["one", "two"],
      testCase "what is written before the first prompt, and beside one, is printed and in no block" $ do
        (m, drawn) <-
          play
            [Write ("banner\r\n\r\n" <> prompt), Write "a thread's\r\n", Expect (Sent "a\r"), Write (replied "a" "one" prompt)]
            [keys "a" <> [enter]]
        contents m @?= ["one"]
        printedOf drawn @?= ["banner\r\n", "a thread's", "one"],
      testCase "a program that marks nothing has its output printed when it exits" $ do
        (m, drawn) <- play [Write "one\r\ntwo\r\n", Exit (Process.Exited ExitSuccess)] []
        contents m @?= []
        printedOf drawn @?= ["one\r\ntwo"],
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
        stored m @?= [("a", "one", Just Failed), ("b", "", Nothing)],
      testCase "a full-screen program's marks do not move the watermark" $ do
        m <- output [outputStart <> "kept\r\n\ESC[?1049h\ESC]133;C\afull\ESC[?1049l" <> ended "0" <> prompt]
        contents m @?= ["kept"],
      testCase "a full-screen program's screen is no block's output" $ do
        (m, _) <- play [Write prompt, Expect (Sent "a\r"), Write (outputStart <> "\ESC[?1049h\r\nfull"), Exit (Process.Exited ExitSuccess)] [keys "a" <> [enter]]
        contents m @?= [""],
      testCase "a child that marks only its prompts has its blocks end at the next, without its echo" $
        for_ (map (`chunks` ("a\r\nout\r\n" <> prompt)) [1, 2, 3, 100]) $ \ws -> do
          m <- output ws
          stored m @?= [("a", "out", Just Unknown)],
      testCase "output that is no echo is kept, from a child that echoes nothing" $
        for_ [("out\r\n", "out"), ("a1\r\na\r\n", "a1\r\na"), ("\r\nout\r\n", "\r\nout")] $ \(written, kept) -> do
          m <- output [written <> prompt]
          stored m @?= [("a", kept, Just Unknown)],
      testCase "output that is no echo is shown as it comes" $ do
        (_, drawn) <- play [Write prompt, Expect (Sent "a\r"), Write "Name? "] [keys "a" <> [enter], [], []]
        assertBool "a question, once the child is quiet" ("Name?" `T.isInfixOf` show drawn)
        let out = numbered 60 <> "\r\n"
        (m, drawn') <- play [Write prompt, Expect (Sent "a\r"), Write out] [keys "a" <> [enter]]
        assertBool "what scrolls away" (not (null [() | Printed p <- drawn', "line 1" `BS.isInfixOf` p]))
        map (BS.isPrefixOf "line 1\r\n" . content) (toList (blocks m.store)) @?= [True],
      testCase "regression 187: rows held back as a possible echo are printed once the child is quiet" $ do
        (_, drawn) <-
          playAs
            generic {echoes = ChildEditorEchoes (Just "\ESC[?1l\ESC>")}
            [Write prompt, Expect (Sent "a\r"), Write ("Pick one:\r\n" <> BS.concat (replicate 30 "-\r\n") <> "Which? ")]
            [keys "a" <> [enter], [], []]
        -- The child's exit would print them too, after the question was last drawn.
        let asks d = "Which?" `T.isInfixOf` show d
            untilAsked = reverse (dropWhile (not . asks) (reverse drawn))
        assertBool "the question is drawn" (any asks drawn)
        assertBool "what came before it is printed by then" (any ("Pick one:" `BS.isInfixOf`) (printedOf untilAsked)),
      testCase "an echo longer than the screen, or wrapped by the child's editor, is dropped" $ do
        let long = BS.replicate 3000 0x61
            wrapped = BS.intercalate "\r\n" (chunks 80 long)
        for_ [long, wrapped, BS.intercalate " \b" (chunks 80 long)] $ \echoed -> do
          (m, drawn) <-
            play
              [Write prompt, Expect (Sent (long <> "\r")), Write (echoed <> "\r\nout\r\n" <> prompt)]
              [pasted (decodeUtf8 long)]
          contents m @?= ["out"]
          printedOf drawn @?= ["out"],
      -- As bash echoes a paste: highlighted, then drawn again without that.
      testCase "an echo that the child's editor draws twice is dropped" $ do
        (m, _) <-
          play
            [ Change raw,
              Write ("\ESC[?2004h" <> prompt),
              Expect (Sent "\ESC[200~x a\ny b\ESC[201~\r"),
              Write "\ESC[7mx a\ESC[27m\r\n\r\ESC[7my b\ESC[27m\ESC[A\r\ESC[6Cx a\r\n\ry b\r\n\ESC[?2004l\rout\r\n",
              Write prompt
            ]
            [pasted "x a\ny b"]
        stored m @?= [("x a\ny b", "out", Just Unknown)],
      -- The bytes of bash 5.3: it draws its prompt again among them.
      testCase "regression 177: a paste that ends in a blank line, which the child's editor draws twice, runs once" $ do
        for_ [("", ""), (outputStart, ended "0")] $ \(c, d) -> do
          (m, _) <-
            play
              [Change raw, Write ("\ESC[?2004h" <> d <> prompt), Expect (Sent "\ESC[200~a\nb\n\ESC[201~\r"), Write (bashPasteTwice <> c <> "one\r\n"), Write ("two\r\n" <> d <> "\ESC[?2004h" <> prompt), Expect (Sent "\ESC[200~c\ESC[201~\r")]
              [pasted "a\nb\n" <> keys "c" <> [enter]]
          map (\(i, _, _) -> i) (stored m) @?= ["a\nb\n", "c"]
          assertBool "all of its output" (all ("one\r\ntwo" `BS.isSuffixOf`) (take 1 (contents m))),
      testCase "regression 178: lines that write nothing print nothing" $ do
        let py = "\ESC]133;A\apy> \ESC]133;B\a"
        (_, drawn) <-
          play
            [Change cooked, Write py, Expect (Sent "1\r\rx\r2\r"), Write "1\r\n\r\nx\r\n2\r\n", Write ("1\r\n" <> py <> py <> py <> "2\r\n" <> py)]
            [pasted "1\n\nx\n2"]
        printedOf drawn @?= ["1", "2"],
      testCase "lines that the line discipline echoes at once are dropped, each from its place" $ do
        (m, _) <-
          play
            [Change cooked, Write prompt, Expect (Sent "a\rb\r"), Write ("a\r\nb\r\none\r\n" <> prompt <> "two\r\n" <> prompt)]
            [pasted "a\nb"]
        contents m @?= ["one", "two"],
      testCase "regression 175: a prompt drawn again sends nothing queued, from a child that marks only its prompts" $
        for_ ["a", ""] $ \input -> do
          let echoed = input <> "\r\n"
          (m, _) <-
            play
              [ Write prompt,
                Expect (Sent (input <> "\r")),
                Write ("\r" <> prompt),
                Write ("\r" <> prompt <> echoed <> "one\r\n" <> prompt),
                Expect (Sent "b\r"),
                Write ("b\r\ntwo\r\n" <> prompt)
              ]
              [keys (decodeUtf8 input) <> [enter] <> keys "b" <> [enter]]
          contents m @?= ["one", "two"],
      testCase "a new prompt where the input was sent ends it once the child is quiet, if there was no echo" $ do
        (m, _) <-
          play
            [Write prompt, Expect (Sent "a\r"), Write ("\r" <> prompt), Expect (Sent "b\r")]
            [keys "a" <> [enter] <> keys "b" <> [enter], [], []]
        m.queued @?= mempty,
      -- Its row is above the input's, and nothing was erased (DESIGN.md §7.3).
      testCase "a prompt that the program moved up is a new one after the echo" $ do
        (m, _) <-
          play
            [Write ("\r\n\r\n" <> prompt), Expect (Sent "a\r"), Write ("a\r\n\ESC[H" <> prompt), Expect (Sent "b\r")]
            [keys "a" <> [enter] <> keys "b" <> [enter]]
        m.queued @?= mempty,
      -- The bytes ghci 9.12.4 writes, whose prompt's end is marked before its
      -- text, so that only the sequence says where the echo ends.
      testCase "an echo ends at what the child's editor ends it with, if the profile knows that" $ do
        let ghci = "\ESC[?1h\ESC=\ESC]133;A\a\ESC]133;B\aghci> "
            done = "\ESCE\ESC[?1l\ESC>"
            script n =
              [Write ghci, Expect (Sent "1 + 1\r")]
                <> map Write (chunks n ("1 + 1" <> done <> "2\r\n" <> ghci))
                <> [Expect (Sent "a\rb\r"), Write ("a" <> done <> "1\r\n" <> ghci <> "b" <> done <> "2\r\n" <> ghci)]
        for_ [1, 7, 1000] $ \n -> do
          (m, _) <- playAs generic {echoes = ChildEditorEchoes (Just "\ESC[?1l\ESC>")} (script n) [keys "1 + 1" <> [enter] <> pasted "a\nb"]
          stored m @?= [("1 + 1", "2", Just Unknown), ("a\nb", "1", Just Unknown), ("b", "2", Just Unknown)],
      testCase "a child that reads cooked lines is sent them unechoed" $ do
        (m, _) <-
          playAs
            generic {echoes = CookedChild}
            [ Change cooked,
              Write prompt,
              Expect (SentUnechoed "a\r"),
              Write ("\r\none\r\n" <> prompt),
              Expect (SentUnechoed "b\r"),
              -- Its output is the input, and is no echo.
              Write ("\r\nb\r\n" <> prompt)
            ]
            [keys "a" <> [enter] <> keys "b" <> [enter]]
        contents m @?= ["one", "b"],
      -- Each line's end is echoed once the child has read the line before, which it
      -- may still be running.
      testCase "regression 179: the ends of several unechoed lines are no output, whenever they are echoed" $
        for_ ["\r\n\r\none\r\n" <> prompt <> "two\r\n", "\r\none\r\n" <> prompt <> "\r\ntwo\r\n"] $ \written -> do
          (m, _) <-
            playAs
              generic {echoes = CookedChild}
              [Change cooked, Write prompt, Expect (SentUnechoed "a\rb\r"), Write (written <> prompt)]
              [pasted "a\nb"]
          contents m @?= ["one", "two"],
      -- The first line of the loop is echoed with a prompt on the right, so that it is
      -- not found, and the later ones are.
      testCase "regression 180: lines echoed at continuation prompts are counted, and the last one's output is kept" $ do
        let out = numbered 60
        (m, drawn) <-
          play
            [ Change raw,
              Write prompt,
              Expect (Sent "a\rfor\rx\rdone\r"),
              Write ("a\r\none\r\n" <> prompt <> "for   right\r\n" <> askMore <> "x\r\n" <> askMore <> "done\r\n" <> out <> "\r\n" <> prompt),
              Expect (Sent "b\r")
            ]
            [pasted "a\nfor\nx\ndone" <> keys "b" <> [enter]]
        m.queued @?= mempty
        take 2 (contents m) @?= ["one", out]
        BS.intercalate "\r\n" (printedOf drawn) @?= "one\r\n" <> out,
      testCase "regression 181: a prompt drawn again is forgotten once the child asks for more" $ do
        (m, _) <-
          play
            [ Change raw,
              Write prompt,
              Expect (Sent "for\r"),
              Write ("\r" <> prompt <> "for   right\r\n" <> askMore),
              Expect (Sent "done\r"),
              Write "done\r\none\r\n",
              Write ("two\r\n" <> prompt)
            ]
            [keys "for" <> [enter], keys "done" <> [enter], []]
        contents m @?= ["one\r\ntwo"],
      -- The bytes of bash 5.3, as for regression 177. All of the echo is never found.
      testCase "regression 183: a prompt drawn again within an echo sends nothing queued while the input runs quietly" $ do
        (m, _) <-
          play
            [Change raw, Write ("\ESC[?2004h" <> prompt), Expect (Sent "\ESC[200~a\nb\n\ESC[201~\r"), Write bashPasteTwice]
            [pasted "a\nb\n" <> keys "c" <> [enter], [], [], []]
        length m.queued @?= 1,
      testCase "regression 184: a later line's echo that scrolls away is not printed, and its output is" $ do
        let long = BS.replicate 3000 0x61
            out = numbered 60
        for_ [(long <> "\r\n", "two"), ("", BS.replicate 2500 0x61 <> "b"), ("", out)] $ \(echoed, written) ->
          for_ [[Write prompt], [Exit (Process.Exited ExitSuccess)]] $ \ends -> do
            (m, drawn) <-
              play
                ([Change raw, Write prompt, Expect (Sent ("a\r" <> long <> "\r")), Write ("a\r\none\r\n" <> prompt)] <> map Write (chunks 1000 (echoed <> written <> "\r\n")) <> ends)
                [pasted ("a\n" <> decodeUtf8 long)]
            contents m @?= ["one", written]
            BS.intercalate "\r\n" (printedOf drawn) @?= "one\r\n" <> written,
      testCase "regression 185: an echo is found at a prompt for more whose end is not marked" $ do
        (m, _) <-
          play
            [Change raw, Write prompt, Expect (Sent "for\r"), Write "for\r\n\ESC]133;A;k=s\a> ", Expect (Sent "done\r"), Write ("done\r\none\r\n" <> prompt)]
            [keys "for" <> [enter], keys "done" <> [enter]]
        contents m @?= ["one"],
      testCase "regression 186: what a job writes at a prompt whose end is not marked is printed, and is not the input's" $ do
        let start = "\ESC]133;A\a$ "
            more = "\ESC]133;A;k=s\a> "
            job = "job done\r\n"
        (m, drawn) <-
          play
            [Change raw, Write (start <> job), Expect (Sent "a\r"), Write ("a\r\none\r\n" <> start), Expect (Sent "b\r"), Write ("b\r\ntwo\r\n" <> start)]
            [keys "a" <> [enter], keys "b" <> [enter]]
        contents m @?= ["one", "two"]
        -- A prompt on one row is not printed.
        printedOf drawn @?= ["$ job done", "one", "two"]
        for_ [(more, ["> job done", "one"]), (more <> "\ESC]133;B\a", ["job done", "one"])] $ \(asked, out) -> do
          (m', drawn') <-
            play
              [Change raw, Write prompt, Expect (Sent "for\r"), Write ("for\r\n" <> asked <> job), Expect (Sent "done\r"), Write ("done\r\none\r\n" <> prompt)]
              [keys "for" <> [enter], keys "done" <> [enter]]
          contents m' @?= ["one"]
          printedOf drawn' @?= out,
      testCase "regression 182: an echo that ends in a line feed and then a carriage return hides no output" $
        for_ (map (`chunks` ("a\n\rone\r\n" <> prompt)) [1, 100]) $ \ws -> do
          m <- output ws
          contents m @?= ["one"],
      testCase "one that turns out to read keys is told of once, and its echo is looked for" $ do
        (m, drawn) <-
          playAs
            generic {echoes = CookedChild}
            [Change raw, Write prompt, Expect (Sent "a\r"), Write ("a\r\none\r\n" <> prompt), Expect (Sent "b\r"), Write ("b\r\ntwo\r\n" <> prompt)]
            [keys "a" <> [enter] <> keys "b" <> [enter]]
        contents m @?= ["one", "two"]
        notices "does not read cooked lines" drawn @?= 1,
      testCase "a line too long for a child that reads cooked lines is refused, and the next is sent" $ do
        let cookedAs = playAs generic {echoes = CookedChild}
            longest = T.replicate 4095 "x"
        (_, drawn) <- cookedAs [Change cooked, Write prompt, Expect (SentUnechoed "b\r")] [pasted (longest <> "x") <> keys "b" <> [enter]]
        notices "not sent" drawn @?= 1
        (_, drawn') <- cookedAs [Change cooked, Write prompt, Expect (SentUnechoed (encodeUtf8 longest <> "\r"))] [pasted longest]
        notices "not sent" drawn' @?= 0
        -- One that waited is refused when its turn comes.
        (m, _) <-
          cookedAs
            [Change cooked, Write prompt, Expect (SentUnechoed "a\r"), Write ("\r\n" <> prompt), Expect (SentUnechoed "b\r")]
            [keys "a" <> [enter] <> pasted (longest <> "x") <> keys "b" <> [enter]]
        m.queued @?= mempty,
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
          stored m @?= [("a", "out", Just Succeeded), ("# note", "", Just Unknown), ("b", "more", Just Succeeded)],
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
        stored m @?= [("a\nb", "one", Just Unknown), ("b", "two", Just Unknown)]
        -- A shell marks the end of a syntax error, and not its start.
        (m', _) <-
          play
            [Write prompt, Expect (Sent "a\r)\r"), Write (replied "a" "one" prompt <> ")\r\nerror\r\n" <> ended "2" <> prompt)]
            [pasted "a\n)"]
        stored m' @?= [("a\n)", "one", Just Succeeded), (")", "error", Just Failed)],
      -- Its rows scrolled away before the prompt that says it ran.
      testCase "regression 148: a later line's block has the start of long output" $ do
        let out = numbered 60
            first' = "a\r\none\r\n" <> prompt <> "b\r\n" <> out <> "\r\n"
        for_ [[Write (first' <> prompt)], [Write first', Exit (Process.Exited ExitSuccess)]] $ \ends -> do
          (m, drawn) <- play ([Write prompt, Expect (Sent "a\rb\r")] <> ends) [pasted "a\nb"]
          contents m @?= ["one", out]
          BS.intercalate "\r\n" (printedOf drawn) @?= "one\r\n" <> out,
      testCase "regression 129: a later line that the child exits in has its output, from a child that marks only its prompts" $ do
        (m, _) <-
          play
            [Write prompt, Expect (Sent "a\rexit\r"), Write ("a\r\none\r\n" <> prompt <> "exit\r\nbye\r\n"), Exit (Process.Exited ExitSuccess)]
            [pasted "a\nexit"]
        stored m @?= [("a\nexit", "one", Just Unknown), ("exit", "bye", Just Unknown)],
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
        stored m @?= [("a\nb", "one", Just Succeeded), ("b", "two", Just Failed), ("later", "three", Just Succeeded)],
      -- As zsh does, which asks whether to list its completions.
      testCase "regression 160: an input queued after a C-d that is answered with no mark goes out once the child is quiet" $ do
        (m, _) <-
          play
            [Write prompt, Expect (Sent "if x\r"), Write ("if x\r\n" <> askMore), Expect (Sent "\EOT"), Write "\r\nlist all? ", Expect (Sent "later\r")]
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
        assertBool "printed" (any ("two" `BS.isInfixOf`) (printedOf drawn)),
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
    -- A terminal whose child has its own line editor.
    raw = cooked {canonical = False, echo = False}
    floodLines = numbered 40000
    -- So many lines of output.
    numbered n = BS.intercalate "\r\n" ["line " <> show i | i <- [1 .. n :: Int]]
    printedOf drawn = [p | Printed p <- drawn]
    -- How many of the texts canopy printed of itself have this in them.
    notices t drawn = length [() | c@(Committed _) <- drawn, t `T.isInfixOf` show c]
    -- A prompt for more of an input.
    askMore = "\ESC]133;A;k=s\a> \ESC]133;B\a"
    -- The bytes of bash 5.3 for a paste of @a@, @b@ and a blank line, which it
    -- draws twice.
    bashPasteTwice = "\ESC[7ma\ESC[27m\r\n\r\ESC[7mb\ESC[27m\r\n\r\ESC[A\ESC[A" <> prompt <> "a\r\n\rb\r\n\r\ESC[A\r\n\ESC[?2004l\r"
    flood = floodLines <> "\r\n"

-- | Run a whole session against a scripted child and host: the model it ends
-- with, and what was drawn.
play :: [Step] -> [[Event]] -> IO (Model, [Drawn])
play = playWith testSettings testSize

-- | 'play', driving the child by this profile.
playAs :: Profile -> [Step] -> [[Event]] -> IO (Model, [Drawn])
playAs p = playWith testSettings {profile = p} testSize
