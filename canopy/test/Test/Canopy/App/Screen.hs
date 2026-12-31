-- | What the user sees (DESIGN.md §8.3, §11.2): whole sessions through the
-- loop, drawn by tendril's screen on a headless libghostty terminal, which is
-- the host. A golden is the host's screen after each frame that changed it, so
-- it shows output animating in place, and that it is printed once. After a
-- change that moves one, read the new file before it is accepted
-- (@--accept@), and the commit says why it is right (§11.1).
module Test.Canopy.App.Screen (tests) where

import Canopy.App.Event (Event (..))
import Canopy.App.Host (Drawn (..))
import Canopy.App.Interpret (gridSize)
import Canopy.App.Model (Model (..))
import Canopy.App.View (ChildFrame (..), rowLine)
import Canopy.Child (Sent (..), Step (..))
import Canopy.Child.Model (ChildEvent (..), ChildId (..))
import Canopy.Session.Block (Block, content)
import Canopy.Session.Store (blocks)
import Data.ByteString qualified as BS
import Data.Text qualified as T
import Data.Vector (Vector)
import Data.Vector qualified as V
import Effectful (Eff, IOE, runEff, (:>))
import Ghostty.Effectful (Ghostty, runGhostty)
import Ghostty.Effectful.Cell (Cell (..), CellWidth (..))
import Ghostty.Effectful.Color qualified as Rgb
import Ghostty.Effectful.Format (Format (..), format, formatOptions)
import Ghostty.Effectful.Render (allRows, cells, withFrame, withRenderState)
import Ghostty.Effectful.Terminal (GridSize (..), Terminal, TerminalData (..), TerminalOption (..), extent, feed, getT, noCellPixels, resize, setT, terminalConfig, withTerminal)
import Tendril.Render.Doc (Inline (..), Line (..))
import Tendril.Render.Style (Color (..), Style (..), plain)
import Tendril.Term.Input (Size (..))
import Tendril.Term.Output (Reflow (..), Sync (..))
import Tendril.Term.Screen (Display (..), newScreen)
import Tendril.Term.Screen qualified as Screen
import Tendril.Text.Width (WidthMode (..))
import Test.Canopy.App.Support (chunks, ended, outputStart, playWith, prompt)
import Test.Canopy.App.Update (enter, keys, testSettings)
import Test.QuickCheck (Gen, Property, choose, counterexample, elements, forAll, forAllShrink, frequency, ioProperty, listOf, shrinkList, vectorOf, (===), (==>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Golden (goldenVsStringDiff)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))
import Test.Tasty.QuickCheck (testProperty)

tests :: TestTree
tests =
  testGroup
    "Canopy.App.View"
    [ golden "typing" "output while typing" $
        [wrote prompt, keys "count" <> [enter], wrote ("count\r\n" <> outputStart <> "one\r\n")]
          <> [keys "ne", wrote "two\r\n", keys "xt", wrote "three\r\n", [enter]]
          <> [wrote ("four\r\n" <> ended "0" <> prompt), wrote ("next\r\n" <> outputStart <> "five\r\n" <> ended "0" <> prompt)],
      golden "progress" "a progress bar animates in place and is printed once" $
        [wrote prompt, keys "get" <> [enter], wrote ("get\r\n" <> outputStart)]
          <> [wrote ("\r[" <> BS.replicate n 0x23 <> BS.replicate (4 - n) 0x20 <> "]") | n <- [0 .. 4]]
          <> [wrote ("\r\ndone\r\n" <> ended "0" <> prompt)],
      golden "scrolling" "output taller than the screen scrolls into the host's scrollback" $
        [wrote prompt, keys "long" <> [enter], wrote ("long\r\n" <> outputStart)]
          <> [wrote (BS.concat ["line " <> show i <> "\r\n" | i <- [n .. n + 4 :: Int]]) | n <- [1, 6, 11]]
          <> [wrote (ended "0" <> prompt)],
      golden "rows" "rows drawn over each other by a cursor that moves up among them" $
        [wrote prompt, keys "up" <> [enter], wrote ("up\r\n" <> outputStart <> "a 0%\r\nb 0%\r\nc 0%\r\n")]
          <> [wrote "\ESC[3A\ra 50%", wrote "\r\n\nc 99%\ESC[2A", wrote ("\ra 100%\r\nb 100%\r\nc 100%\r\n" <> ended "0" <> prompt)],
      golden "clear" "a clear starts the running output again, under what was printed" $
        [wrote prompt, keys "a" <> [enter], wrote ("a\r\n" <> outputStart <> "kept\r\n" <> ended "0" <> prompt)]
          <> [keys "top" <> [enter], wrote ("top\r\n" <> outputStart <> "frame 1\r\n"), wrote "\ESC[H\ESC[2Jframe 2\r\n", wrote (ended "0" <> prompt)],
      golden "hold" "synchronized output is drawn as it was until it ends" $
        [wrote prompt, keys "s" <> [enter], wrote ("s\r\n" <> outputStart <> "frame 1")]
          <> [wrote "\ESC[?2026h\r\ESC[Khalf", keys "x", wrote "\rframe 2\ESC[?2026l", wrote ("\r\n" <> ended "0" <> prompt)],
      -- Regression 146 (DESIGN.md §12.2): the rows went until the hold ended, in
      -- a frame drawn meanwhile.
      testCase "regression 146: a clear in synchronized output is not seen until it ends" $ do
        let started = [wrote prompt, keys "s" <> [enter], wrote ("s\r\n" <> outputStart <> "frame 1")]
            held = "> s\nframe 1\n>\ncursor 2 2\n"
        for_ ["\ESC[H\ESC[2J", "\ESC[H\ESC[J", "\ESC[A\r\ESC[J"] $ \clear -> do
          during <- screens (started <> [wrote ("\ESC[?2026h" <> clear <> "half")])
          viaNonEmpty last during @?= Just held
          after <- screens (started <> [wrote ("\ESC[?2026h" <> clear <> "half"), wrote "\rframe 2\ESC[?2026l"])
          viaNonEmpty last after @?= Just "> s\nframe 2\n>\ncursor 2 2\n"
        -- What scrolls away after it is printed above them.
        long <- screens (started <> [wrote ("\ESC[?2026h\ESC[H\ESC[2J" <> BS.intercalate "\r\n" ["line " <> show i | i <- [1 .. 9 :: Int]])])
        viaNonEmpty last long @?= Just "> s\nline 1\nframe 1\n>\ncursor 3 2\n",
      -- Regression 152 (DESIGN.md §7.3): none of it was printed.
      testCase "regression 152: a job's output at the prompt of a child that marks no prompt's end is printed whole" $ do
        let start = "\ESC]133;A\a$ "
            ls = ["line " <> show i | i <- [1 .. 20 :: Int]]
        shown <- screens [wrote start, keys "a" <> [enter], wrote ("a\r\n" <> outputStart <> ended "0" <> start), wrote ("\r\n" <> BS.concat (map (<> "\r\n") ls)), keys "s" <> [enter]]
        let final = maybe [] T.lines (viaNonEmpty last shown)
        filter ("line" `T.isPrefixOf`) final @?= map decodeUtf8 ls,
      -- Regression 153 (DESIGN.md §7.3): only what was above the cursor's old
      -- row was captured, which here is nothing.
      testCase "regression 153: what follows a selective erase of the screen is in the block" $
        for_ ["\ESC[H\ESC[?2J", "\ESC[H\ESC[?J"] $ \clear -> do
          m <- blockOf [wrote "one", wrote (clear <> "after")]
          map content m @?= ["after"],
      -- Regression 154 (DESIGN.md §12.2): the frame drawn in the hold had the
      -- alternate screen's rows.
      testCase "regression 154: a full-screen program's rows are not drawn when it leaves in synchronized output" $ do
        let started = [wrote prompt, keys "s" <> [enter], wrote ("s\r\n" <> outputStart <> "one"), wrote "\ESC[?1049h\ESC[Hfull\r\nscreen\r\nhere"]
            leaves = wrote "\ESC[?2026h\ESC[?1049l"
        during <- screens (started <> [leaves, keys "x"])
        assertBool (show during) (not (any (\s -> any (`T.isInfixOf` s) ["full", "screen", "here"]) during))
        after <- screens (started <> [leaves, wrote "\ESC[?2026l"])
        viaNonEmpty last after @?= Just "> s\none\n>\ncursor 2 2\n",
      testCase "a cell's colours are the host's, but those the child has changed" $ do
        ls <- styled "\ESC[31ma\ESC[32mb\ESC[38;2;1;2;3mc\ESC[0m\ESC[41m\ESC[K\ESC]4;2;#040506\a"
        [(t, s.foreground, s.background) | Run s t <- take 3 ls]
          @?= [("a", Palette 1, Default), ("b", Rgb 4 5 6, Default), ("c", Rgb 1 2 3, Default)]
        -- Cells erased with a background have the colour and no style.
        [(T.length t, s.background) | Run s t <- drop 3 ls] @?= [(17, Palette 1)],
      -- Regression 155 (DESIGN.md §8.3): the entry was found by its colour, so
      -- a true colour that equals one was drawn in the host's theme.
      testCase "regression 155: an erased cell's colour is the one that the program named" $ do
        let entry = Rgb.Rgb 10 20 30
            erases sgr = "\ESC[" <> sgr <> "m\ESC[K"
            backgrounds = fmap (\ls -> [s.background | Run s _ <- ls])
            -- Entries 4 and 5 are of one colour, as the terminal starts.
            twice = Rgb.setPaletteColor 4 entry . Rgb.setPaletteColor 5 entry
        for_ [("48;2;10;20;30", Rgb 10 20 30), ("44", Palette 4), ("45", Palette 5), ("48;5;200", Palette 200)] $ \(sgr, colour) ->
          backgrounds (styledWith twice (erases sgr)) >>= (@?= [colour])
        -- One that the child has changed to the colour of another.
        backgrounds (styledWith twice (erases "46" <> "\ESC]4;6;#0a141e\a")) >>= (@?= [Rgb 10 20 30]),
      -- Regression 156 (DESIGN.md §8.3): the held rows were drawn with the
      -- palette as the program had changed it since.
      testCase "regression 156: a palette changed in synchronized output is not seen until it ends" $
        for_ ["\ESC[44m\ESC[K", "\ESC[44mb"] $ \cell -> do
          let started = [wrote prompt, keys "s" <> [enter], wrote ("s\r\n" <> outputStart <> cell)]
              changes = [wrote "\ESC[?2026h\ESC]4;4;#010203\a", keys "x"]
              changed evs = any (\f -> any (`BS.isInfixOf` f) ["48;2;1;2;3", "48:2::1:2:3", "48:2:1:2:3"]) . snd <$> session evs
          during <- changed (started <> changes)
          after <- changed (started <> changes <> [wrote "\ESC[?2026l"])
          (cell, during, after) @?= (cell, False, True),
      testCase "a row's blank end is not drawn, and a wide character is drawn once" $ do
        ls <- styled (encodeUtf8 @Text "a \20363\ESC[1mb\ESC[0m   ")
        ls @?= [Run plain "a \20363", Run plain {bold = True} "b"],
      -- Regression 145 (DESIGN.md §7.3): the formatter gives such a row the
      -- wide character that wrapped from it, which the next piece had too.
      testCase "regression 145: a wide character that wraps between two pieces is captured once" $ do
        let out = encodeUtf8 @Text ("1234567890123456789\20363" <> T.replicate 7 "\r\nx")
        m <- blockOf [wrote (out <> "\r\n")]
        map content m @?= [out]
        -- With a gap before the column, which the cursor moved over.
        gap <- blockOf [wrote (encodeUtf8 @Text ("12\ESC[40C\20363" <> T.replicate 7 "\r\nx" <> "\r\n"))]
        map content gap @?= [encodeUtf8 @Text ("12" <> T.replicate 17 " " <> "\20363" <> T.replicate 7 "\r\nx")],
      -- Regression 150 (DESIGN.md §7.3, D53): the host kept a line break after
      -- each part of the line that had scrolled away.
      testCase "regression 150: a line that scrolls away in parts is one line on the host" $ do
        let long = T.concat ["<" <> show i <> ">" | i <- [1 .. 300 :: Int]]
            out = "\ESC[1m\ESC]8;;http://x\ESC\\before\r\n" <> encodeUtf8 (T.replace "<99>" "\20363" long)
        for_ [7, 64, 5000] $ \size -> do
          (_, frames) <- session ([wrote prompt, keys "a" <> [enter], wrote ("a\r\n" <> outputStart)] <> map wrote (chunks size out) <> [wrote ("\r\nafter\r\n" <> ended "0" <> prompt)])
          wide <- maybe (fail "no grid") pure (GridSize <$> extent 2000 <*> extent 8)
          g <- grid
          -- Widened, the host joins the rows that it wrapped itself.
          shown <- terminal g $ \t -> do
            setT t SetScrollbackMaxBytes Nothing
            _ <- feed t "\ESC[?2027h"
            _ <- feed t (BS.concat (reverse frames))
            _ <- resize t wide noCellPixels
            decodeUtf8 <$> format t (formatOptions Plain)
          map T.stripEnd (take 4 (T.lines shown)) @?= ["> a", "before", T.replace "<99>" "\20363" long, "after"],
      testCase "an unfinished line is shown as it is written" $ do
        shown <- screens [wrote prompt, keys "a" <> [enter], wrote ("a\r\n" <> outputStart), wrote (BS.replicate 410 0x78 <> "end")]
        assertBool (show shown) (maybe False ("xxxend\n" `T.isInfixOf`) (viaNonEmpty last shown)),
      -- §14.2's two checks on captured output.
      testProperty "a block's capture, on a fresh terminal, gives back its cells" (forAllShrink output (shrinkList (const [])) (roundtrips . BS.concat)),
      testProperty "a block is captured whole wherever its output is split" $
        forAll ((,) <$> choose (1, 3000) <*> choose (1, 20000)) $ \(n, size) ->
          ioProperty $ do
            let out = BS.concat [show i <> "\r\n" | i <- [1 .. n :: Int]]
            m <- blockOf [[FromChild (Output c0 bs)] | bs <- chunks size out]
            pure (map content m === [BS.dropEnd 2 out])
    ]
  where
    golden name what bursts =
      goldenVsStringDiff what (\ref new -> ["diff", "-u", ref, new]) ("test/golden/" <> name <> ".golden") (dump <$> screens bursts)
    dump shown = encodeUtf8 (T.intercalate "\n" [T.unlines (("--- frame " <> show n) : T.lines s) | (n, s) <- zip [1 :: Int ..] shown])

c0 :: ChildId
c0 = ChildId 0

-- | The child wrote this.
wrote :: ByteString -> [Event]
wrote bs = [FromChild (Output c0 bs)]

-- | The host of a test: 20 columns by 8 rows.
small :: Size
small = Size 20 8 0 0

grid :: IO GridSize
grid = maybe (fail "no grid") pure (gridSize small)

-- | The host's screen, its scrollback included, after each frame that changed
-- it, given bursts of events.
screens :: [[Event]] -> IO [Text]
screens bursts = do
  (_, frames) <- session bursts
  shown <- traverse onHost (drop 1 (scanl' (<>) "" (reverse frames)))
  pure (map fst (dedupe (zip shown (Nothing : map Just shown))))
  where
    dedupe = filter (\(a, b) -> Just a /= b)
    onHost bs = do
      g <- grid
      terminal g $ \t -> do
        setT t SetScrollbackMaxBytes Nothing
        _ <- feed t "\ESC[?2027h"
        _ <- feed t bs
        x <- getT t CursorX
        y <- getT t CursorY
        txt <- decodeUtf8 <$> format t (formatOptions Plain)
        pure (T.stripEnd txt <> "\ncursor " <> show y <> " " <> show x <> "\n")

-- | The output of one block, whose events these are, drawn as they come.
blockOf :: [[Event]] -> IO [Block]
blockOf evs = do
  (m, _) <- session ([wrote prompt, keys "a" <> [enter], wrote ("a\r\n" <> outputStart)] <> evs <> [wrote (ended "0" <> prompt)])
  pure (toList (blocks m.store))

-- | Run the loop over the bursts, against a child that is sent anything, and
-- draw what it asked for on a host that keeps what each frame writes, the last
-- first. Nothing the loop sees comes from the drawing, so it can come after.
session :: [[Event]] -> IO (Model, [ByteString])
session bursts = do
  frames <- newIORef []
  screen <-
    newScreen
      Display
        { measure = pure (Just small),
          send = \bs -> True <$ modifyIORef' frames (bs :),
          widthMode = Clusters,
          sync = Synchronized,
          reflow = Rewraps
        }
  (m, drawn) <- playWith testSettings small [Expect (Sent (t <> "\r")) | t <- sentBy bursts] bursts
  for_ drawn $ \case
    Live d -> Screen.draw screen d
    Committed ds -> traverse_ (Screen.enqueue screen . Screen.Document) ds
    Printed bs -> Screen.enqueue screen (Screen.Output bs)
  (m,) <$> readIORef frames

-- | The inputs that the bursts enter, which the script expects.
sentBy :: [[Event]] -> [ByteString]
sentBy bursts = [t | t <- ["count", "next", "get", "long", "up", "a", "top", "s"], any (typedIn t) (tails [ev | ev@(HostInput _ _) <- concat bursts])]
  where
    typedIn t evs = keys (decodeUtf8 t) `isPrefixOf` evs

-- | Run on a terminal of its own.
terminal :: GridSize -> (forall s. Terminal s -> Eff '[Ghostty, IOE] a) -> IO a
terminal g k = runEff (runGhostty (withTerminal (terminalConfig g) k)) >>= either (fail . show) pure

-- | The first row of a terminal fed this, as the view draws it.
styled :: ByteString -> IO [Inline]
styled = styledWith id

-- | The same, on a terminal that starts with this change to its palette.
styledWith :: (Rgb.Palette -> Rgb.Palette) -> ByteString -> IO [Inline]
styledWith change bs = do
  g <- grid
  terminal g $ \t -> do
    getT t ColorPalette >>= setT t SetColorPalette . Just . change
    basePalette <- getT t ColorPalette
    _ <- feed t bs
    palette <- getT t ColorPalette
    row <- rowsOf t
    pure (maybe [] (\cs -> (rowLine ChildFrame {rows = [], palette, basePalette} cs).inlines) (viaNonEmpty head row))

rowsOf :: (Ghostty :> es) => Terminal s -> Eff es [Vector Cell]
rowsOf t = withRenderState t $ \rs -> withFrame rs (allRows >=> traverse cells)

-- | Output of styled text, wide characters, links, blank lines, erasures with
-- a background and lines longer than the screen is wide.
output :: Gen [ByteString]
output = choose (1, 60) >>= (`vectorOf` piece)
  where
    piece :: Gen ByteString
    piece =
      frequency
        [ (6, encodeUtf8 . toText <$> listOf (elements ("ab \20363\233\128512" :: String))),
          (4, pure "\r\n"),
          -- The direct background is the colour that entry 4 starts with.
          (3, elements ["\ESC[1m", "\ESC[31m", "\ESC[44m", "\ESC[48;2;129;162;190m", "\ESC[4:3m", "\ESC[38;2;1;2;3m", "\ESC[0m", "\ESC[7m"]),
          (1, elements ["\ESC[K", "\ESC[5C", "\t"]),
          (1, elements ["\ESC]8;;http://x\ESC\\", "\ESC]8;;\ESC\\"]),
          (1, BS.concat <$> vectorOf 30 (pure "long "))
        ]

-- | The output of a block, as it was captured, shows on a fresh terminal what
-- the output itself does.
roundtrips :: ByteString -> Property
roundtrips out = ioProperty $ do
  -- Ended by a line break, in the plain style, so that both end alike.
  let whole = out <> "\ESC[0m\ESC]8;;\ESC\\\r\n"
  bs <- blockOf [wrote whole]
  g <- grid
  tall <- maybe (fail "no grid") pure (GridSize <$> extent 20 <*> extent 200)
  -- The output on a screen of the child's height, whose rows are filled with
  -- the background as they scroll in, then all of it made visible.
  let shown size t = terminal size $ \h -> do
        setT h SetScrollbackMaxBytes Nothing
        _ <- feed h t
        _ <- resize h tall noCellPixels
        map (V.map seen) <$> rowsOf h
      captured = BS.intercalate "\r\n" (map content bs)
  -- Below a row, as it was below the prompt's in the child's terminal.
  a <- drop 1 <$> shown g ("a\r\n" <> whole)
  b <- shown tall captured
  pure (not (any skipped a) ==> counterexample (show captured) (map V.toList a === take (length a) (map V.toList b)))
  where
    seen c = (if T.null c.text then " " else c.text, c.width, c.style, c.background, c.erased, c.hyperlink)
    -- A row with nothing in it but the column left empty for a wide character.
    -- libghostty-vt 1.0.0 formats it as an empty line as well as a wrapped one
    -- (DESIGN.md §7.3).
    skipped cs = any ((== SpacerHead) . (\(_, w, _, _, _, _) -> w)) cs && all (\(t, w, _, _, _, _) -> t == " " || w == SpacerHead) cs
