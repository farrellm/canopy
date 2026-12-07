-- | Frames: a grid's window drawn over the one before (PLAN.md M2.10,
-- DESIGN.md §5.6, §11.2).
--
-- The property is §11.2's: drawing grids one after another, each frame
-- sending only what changed, leaves the host showing what painting the last
-- frame's window on a fresh host does: the same screen, cell for cell, the
-- same cursor, and nothing in the scrollback, though the grids are taller
-- than the screen. The text is compared without its trailing whitespace: a
-- blank cell drawn as a space and one never written look alike, but the
-- formatter ends a screen at its last row with either.
module Test.Tendril.Render.Diff (tests) where

import Data.Text qualified as T
import Tendril.Render.Diff (Change (..), changes)
import Tendril.Render.Doc
import Tendril.Render.Grid (Grid, GridPos (..))
import Tendril.Render.Layout (layout)
import Tendril.Render.Style (Color (..), Style (..), plain)
import Tendril.Term.Output (Reflow (..), Region, Sync (..), frame, paint, region, resized)
import Tendril.Text.Units (offset)
import Tendril.Text.Width (WidthMode (..))
import Test.QuickCheck (Gen, Property, choose, conjoin, counterexample, cover, elements, forAll, frequency, ioProperty, listOf, listOf1, resize, vectorOf, (===), (==>))
import Test.Tasty (TestTree, adjustOption, testGroup)
import Test.Tasty.Golden (goldenVsString)
import Test.Tasty.HUnit (testCase, (@?=))
import Test.Tasty.QuickCheck (QuickCheckTests (..), testProperty)
import Test.Tendril.Render (cellDiffs, genBox, genDoc, genLine, prompt, rowsOf)
import Test.Tendril.Render.Host (Host (cursor), dump, host, hostCells, hostResized)
import Test.Tendril.Render.Host qualified as Host

tests :: TestTree
tests =
  testGroup
    "Diff"
    [ testGroup "goldens" goldens,
      testGroup "frames" frameCases,
      adjustOption (\(QuickCheckTests n) -> QuickCheckTests (n * 100)) $
        testProperty "a frame over the last shows what painting it whole does" framesShowPaint,
      adjustOption (\(QuickCheckTests n) -> QuickCheckTests (n * 20)) $
        testProperty "after a resize, a frame shows what it would had the region never been drawn" resizeShowsPaint
    ]

-- | The frames' bytes, each grid drawn over the one before.
frames :: Sync -> Word -> [Grid] -> [(ByteString, Region)]
frames sync height = drop 1 . scanl (\(_, r) g -> frame sync height g r) ("", region)

-- * Goldens

-- | A golden of the host after the bytes before and each document's frame,
-- at its width mode, columns and rows.
golden :: String -> Word16 -> Word16 -> ByteString -> [Doc] -> TestTree
golden name cols rows before ds =
  goldenVsString name ("test/golden/render/" <> name <> ".screen") $
    dump <$> host Clusters cols rows (before <> foldMap fst (frames Synchronized (fromIntegral rows) (map (layout Clusters (offset (fromIntegral cols))) ds)))

goldens :: [TestTree]
goldens =
  [ -- A menu opens under the input and closes: the rows it took are
    -- erased, and the output above is untouched.
    golden "diff-menu-closed" 16 6 "earlier\r\n" [withMenu, input "x.lo", input "x.lower"],
    -- Ten lines on a screen four rows high: the window follows the cursor
    -- down and up, and the scrollback keeps nothing of it.
    golden "diff-window" 12 4 "" [tall 9, tall 7, tall 2],
    -- A menu opens below a prompt on the screen's last row: the window
    -- moves down to show it, and the scrollback keeps nothing of it
    -- (regression 53).
    golden "diff-menu-last-row" 16 4 "" [tallInput "x.lo", (tallInput "x.lo") {boxes = [menu]}]
  ]
  where
    input t = doc [Line [Run prompt "> ", Run plain t, Cursor]]
    menu = Box BelowCursor plain {background = Palette 8} [text "lower", text "lookup"]
    withMenu = (input "x.lo") {boxes = [menu]}
    tallInput t = doc ([text ("out " <> show i) | i <- [0 .. 5 :: Int]] <> [Line [Run prompt "> ", Run plain t, Cursor]])

-- | Ten numbered lines, the cursor at the end of one of them.
tall :: Int -> Doc
tall at = doc [Line (Run plain ("line " <> show i) : [Cursor | i == at]) | i <- [0 .. 9 :: Int]]

-- * Frames

frameCases :: [TestTree]
frameCases =
  [ testCase "an unchanged grid sends nothing" $
      map fst (frames Synchronized 4 [abc "abc", abc "abc"]) @?= [first1, ""],
    testCase "one changed cell is a move and that cell, in synchronized output" $
      map fst (frames Synchronized 4 [abc "abc", abc "abd"]) @?= [first1, "\ESC[?2026h\ESC[1Dd\ESC[?2026l"],
    testCase "unsynchronized, the cursor is hidden while a frame draws" $
      map fst (frames Unsynchronized 4 [abc "abc", abc "abd"])
        @?= ["\ESC[0m\ESC]8;;\ESC\\\ESC[?25labc\ESC[K\ESC[?25h", "\ESC[?25l\ESC[1Dd\ESC[?25h"],
    testCase "a cursor that moves alone is moved" $
      map fst (frames Synchronized 4 [abc "abc", layout Clusters (offset 8) (doc [Line [Run plain "a", Cursor, Run plain "bc"]])])
        @?= [first1, "\ESC[?2026h\ESC[2D\ESC[?2026l"],
    testCase "the window holds the cursor, and moves only when it would leave" $
      map ((.top) . snd) (frames Synchronized 4 [layout Clusters (offset 12) (tall i) | i <- [9, 7, 6, 2, 3, 9]]) @?= [6, 6, 6, 2, 2, 6],
    testCase "regression 53: a menu below a prompt on the screen's last row is in the window, as much as fits" $ do
      let g n = layout Clusters (offset 12) (tall 9) {boxes = [Box BelowCursor plain [text ("m" <> show i) | i <- [1 .. n :: Int]]]}
      map ((.top) . snd) (frames Synchronized 4 [layout Clusters (offset 12) (tall 9), g 2, g 5, layout Clusters (offset 12) (tall 9)]) @?= [6, 8, 9, 6],
    testCase "a grid that shrinks shows no room below its last row while rows above are hidden" $
      map ((.top) . snd) (frames Synchronized 4 [layout Clusters (offset 12) (tall 9), layout Clusters (offset 12) (doc [text "a", text "b", text "c", Line [Cursor]])])
        @?= [6, 0],
    testCase "a grid of another width is drawn whole, and the rows below it erased" $
      map fst (frames Synchronized 4 [layout Clusters (offset 4) (doc [text "ab", text "cd"]), layout Clusters (offset 3) (doc [text "ab"])])
        @?= ["\ESC[?2026h\ESC[0m\ESC]8;;\ESC\\ab\ESC[K\r\ncd\ESC[K\ESC[?25l\ESC[?2026l", "\ESC[?2026h\ESC[1A\rab\ESC[K\r\n\ESC[J\ESC[?2026l"],
    testCase "a row of blanks where there was none is erased, not written" $
      map (\c -> (c.cells, c.erase)) (changes Nothing (layout Clusters (offset 4) (doc [text ""]))) @?= [(mempty, True)],
    testCase "regression 50: a wide glyph that changes is drawn with its tail, which did not" $ do
      let g t = layout Clusters (offset 4) (doc [Line [Run plain t, Cursor]])
      map (length . (.cells)) (changes (Just (g "\x1100")) (g "\x1100\x0301")) @?= [2]
      map fst (frames Synchronized 2 [g "\x1100", g "\x1100\x0301"])
        @?= map encodeUtf8 ["\ESC[?2026h\ESC[0m\ESC]8;;\ESC\\\x1100\ESC[K\ESC[?25h\ESC[?2026l" :: Text, "\ESC[?2026h\r\x1100\x0301\ESC[?2026l"],
    testCase "regression 51: the cell after a cluster wide until a VS15 is drawn, which the host blanks in its style" $ do
      let g t = layout Clusters (offset 4) (doc [Line [Run plain {bold = True, link = Just "x:"} t, Run plain "b"]])
          new = g "\x231A\xFE0E"
      h <- host Clusters 4 1 (foldMap fst (frames Synchronized 1 [g "a", new]))
      hostCells h @?= map toList (toList new.rows),
    testCase "regression 52: a wide glyph after a cluster wide until a VS15 is drawn with its tail" $ do
      let g t = layout Clusters (offset 6) (doc [Line [Run plain t, Run plain "\x5BBD", Cursor]])
          (old, new) = (g "a", g "\x231A\xFE0E")
      map (length . (.cells)) (changes (Just old) new) @?= [3]
      ours <- host Clusters 6 1 (foldMap fst (frames Synchronized 1 [old, new]))
      theirs <- host Clusters 6 1 (paint new)
      (hostCells ours, ours.cursor) @?= (hostCells theirs, theirs.cursor)
  ]
  where
    abc t = layout Clusters (offset 8) (doc [Line [Run plain t, Cursor]])
    first1 = "\ESC[?2026h\ESC[0m\ESC]8;;\ESC\\abc\ESC[K\ESC[?25h\ESC[?2026l"

-- * The property

-- | Lay documents out, each like the one before, at one width and mode, and
-- draw them one after another on a host of that width and a generated
-- height. After each frame the host is what painting that frame's window
-- on a fresh host gives: its cells, its cursor, and its text with the
-- scrollback, which so stays empty. The window is the grid's rows from its
-- top, as many as fit, and holds the grid's cursor and the rows below it
-- that the grid reaches, as many as fit with it.
framesShowPaint :: Property
framesShowPaint =
  forAll genCase $ \(mode, sync, cols, height, ds) ->
    let gs = map (layout mode (offset (fromIntegral cols))) ds
        fs = frames sync (fromIntegral height) gs
     in cover 5 (any ((> 0) . (.top) . snd) fs) "a window below the grid's top"
          . cover 20 (any (\(b, _) -> b == "") (drop 1 fs)) "a frame that sends nothing"
          . cover 5 (any (\g -> g.reach > 0 && any (\p -> p.row + 1 >= fromIntegral height) g.cursor) gs) "a box below a cursor on the screen's last row or lower"
          . cover 20 (length gs > 2) "three frames or more"
          $ conjoin
            [ ioProperty $ do
                let sent = foldMap fst (take k fs)
                ours <- host mode cols height sent
                theirs <- host mode cols height (maybe "" paint r.shown)
                let wrong = cellDiffs "painted as" (hostCells ours) (hostCells theirs)
                pure
                  . counterexample ("frame " <> show k <> ": " <> show sent)
                  . counterexample ("painted: " <> maybe "" (show . paint) r.shown)
                  . counterexample (toString (unlines wrong))
                  $ (wrong, ours.cursor, T.stripEnd (Host.text ours), windowed height g r) === ([], theirs.cursor, T.stripEnd (Host.text theirs), True)
            | (k, g, (_, r)) <- zip3 [1 ..] gs fs
            ]
  where
    windowed height g r = case r.shown of
      Nothing -> False
      Just w ->
        rowsOf w == take (fromIntegral height) (drop (fromIntegral r.top) (rowsOf g))
          && length w.rows == min (fromIntegral height) (length g.rows)
          && isJust w.cursor == isJust g.cursor
          && all (\p -> p.row + min g.reach (fromIntegral height - 1) < r.top + fromIntegral height) g.cursor

-- | The host has output above the live region, and the frames of a few
-- documents drawn; then it is made narrower or wider, which reflows its
-- rows, and 'resized' and a frame of the last document at the new width are
-- sent. It then shows what a host given only the output, resized the same,
-- and the frame, does: the region's old rows are gone, wherever the reflow
-- put them, and the output above is untouched. The screen is tall enough
-- that nothing usually reaches the scrollback, which 'resized' cannot reach:
-- a case where either host scrolls is discarded.
resizeShowsPaint :: Property
resizeShowsPaint =
  forAll genResize $ \(mode, sync, cols, cols', output, ds) ->
    let height = 40
        gs = map (layout mode (offset (fromIntegral cols))) ds
        fs = frames sync height gs
        r = maybe region snd (viaNonEmpty last fs)
        (gone, r') = resized Rewraps (fromIntegral cols') r
        g' = layout mode (offset (fromIntegral cols')) (fromMaybe (Doc [] []) (viaNonEmpty last ds))
        (redrawn, _) = frame sync height g' r'
        (fresh, _) = frame sync height g' region
     in cover 20 (cols' < cols) "narrower"
          . cover 20 (cols' > cols) "wider"
          . ioProperty
          $ do
            ours <- hostResized mode cols (fromIntegral height) (output <> foldMap fst fs) cols' (gone <> redrawn)
            theirs <- hostResized mode cols (fromIntegral height) output cols' fresh
            -- The most rows the output and a frame's window took before the
            -- resize: past the screen's last row the host scrolled.
            above <- host mode cols (fromIntegral height) output
            let tallest = foldl' max 0 [length w.rows | (_, fr) <- fs, Just w <- [fr.shown]]
                filled = length (T.lines (Host.text above)) + tallest + 1 >= fromIntegral height
            -- The host just after the resize: the region's rows rewrapped,
            -- and the cursor shown so that its row can be read.
            reflowed <- hostResized mode cols (fromIntegral height) (output <> foldMap fst fs) cols' "\ESC[?25h"
            let wrong = cellDiffs "expected" (hostCells ours) (hostCells theirs)
                -- A reflow with more rows than the screen holds leaves the
                -- cursor on the last row: libghostty-vt drops blank rows below
                -- the output to keep it there, rather than scrolling, and the
                -- formatter's text has no trailing blank rows to count.
                held = maybe False (\c -> c.row + 1 >= height) reflowed.cursor
                scrolled = filled || held || any (\h -> length (T.lines (Host.text h)) >= fromIntegral height - 1) [theirs, reflowed]
            pure
              . counterexample ("sent: " <> show (output <> foldMap fst fs) <> " then " <> show (gone <> redrawn))
              . counterexample (toString (unlines wrong))
              $ not scrolled
              ==> (wrong, ours.cursor, T.stripEnd (Host.text ours)) === ([], theirs.cursor, T.stripEnd (Host.text theirs))

genResize :: Gen (WidthMode, Sync, Word16, Word16, ByteString, [Doc])
genResize = do
  mode <- elements [Clusters, CodePoints]
  sync <- elements [Synchronized, Unsynchronized]
  cols <- choose (2, 24)
  cols' <- choose (2, 24)
  output <- foldMap (\(n, c) -> encodeUtf8 (T.replicate n c) <> "\r\n") <$> resize 3 (listOf ((,) <$> choose (0, 30) <*> elements ["o", "\x5BBD"]))
  first' <- genDoc
  n <- choose (0, 2)
  rest <- mutations n first'
  pure (mode, sync, cols, cols', output, first' : rest)

genCase :: Gen (WidthMode, Sync, Word16, Word16, [Doc])
genCase = do
  mode <- elements [Clusters, CodePoints]
  sync <- elements [Synchronized, Unsynchronized]
  cols <- choose (1, 24)
  height <- choose (1, 8)
  first' <- genTallDoc
  n <- choose (1, 3)
  rest <- mutations n first'
  pure (mode, sync, cols, height, first' : rest)

-- | So many documents, each like the one before.
mutations :: Int -> Doc -> Gen [Doc]
mutations k d
  | k <= 0 = pure []
  | otherwise = mutate d >>= \d' -> (d' :) <$> mutations (k - 1) d'

-- | A document, sometimes taller than the screen.
genTallDoc :: Gen Doc
genTallDoc = frequency [(3, genDoc), (1, Doc <$> resize 12 (listOf1 genLine) <*> resize 2 (vectorOf 1 genBox))]

-- | A document like the one before, as typing, a menu opening or closing,
-- or a line changing makes it; or another.
mutate :: Doc -> Gen Doc
mutate d =
  frequency
    [ (2, genTallDoc),
      (3, typed),
      (2, (\bs -> d {boxes = bs}) <$> frequency [(1, pure []), (1, resize 2 (listOf1 genBox))]),
      (2, changeLine),
      (1, pure d)
    ]
  where
    typed = do
      t <- elements ["x", "ab", " ", "\x5BBD", "\x0301", "e\x0301", "\n"]
      pure d {lines = onLast (\(Line is) -> Line (beforeCursor (Run plain t) is)) d.lines}
    beforeCursor x is = case break (== Cursor) is of
      (before, after) -> before <> [x] <> after
    changeLine = do
      i <- choose (0, length d.lines)
      l <- genLine
      drop' <- elements [False, True]
      pure d {lines = take i d.lines <> [l | not drop'] <> drop (i + 1) d.lines}
    onLast f ls = case reverse ls of
      l : rest -> reverse (f l : rest)
      [] -> [f (Line [])]
