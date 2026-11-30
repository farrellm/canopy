-- | One keystroke's frame (PLAN.md M2.10, DESIGN.md §5.6, §12.3): a REPL
-- session 160 columns wide drawn over the frame before it on a screen 50
-- rows high, 200 lines of it through a window.
--
-- The grids are laid out beforehand: this is 'frame' alone, the diff and
-- its bytes, not layout. @unchanged@ sends nothing; @typed@ changes one
-- cell and moves the cursor; @scrolled@ is a new prompt on the line below,
-- which moves the window down a row and so changes every row of it;
-- @first@ draws the window from nothing. @menu@ opens a box of eight rows
-- below the cursor in a session of 30 lines, which the screen holds whole:
-- below a prompt on the screen's last row, the window would hide it.
module Bench.Tendril.Render (benchmarks) where

import Data.ByteString qualified as BS
import Tendril.Render.Doc (Anchor (..), Box (..), Doc (..), Inline (..), Line (..), doc, text)
import Tendril.Render.Grid (Grid)
import Tendril.Render.Layout (layout)
import Tendril.Render.Style (Color (..), Style (..), plain)
import Tendril.Term.Output (Region, Sync (..), frame, paint, region)
import Tendril.Text.Units (offset)
import Tendril.Text.Width (WidthMode (..))
import Test.Tasty.Bench (Benchmark, bench, bgroup, env, whnf)

-- | The benchmark tree.
benchmarks :: Benchmark
benchmarks =
  env (pure frames) $ \(~(Frames g r typed scrolled shortR menu)) ->
    bgroup
      "Render"
      [ bench "frame unchanged" (whnf (sent g) r),
        bench "frame typed" (whnf (sent typed) r),
        bench "frame scrolled" (whnf (sent scrolled) r),
        bench "frame first" (whnf (sent g) region),
        bench "frame menu" (whnf (sent menu) shortR)
      ]
  where
    frames = Frames long (drawn long) (session 200 "x") scrolledBy1 (drawn (session 30 "x")) withMenu
    long = session 200 ""
    scrolledBy1 = grid' (doc (output 199 <> [Line [Run prompt ">>> ", Run plain "print(x.x)"], Line [Run prompt ">>> ", Cursor]]))
    withMenu = grid' (sessionDoc 30 "x") {boxes = [Box BelowCursor plain {background = Palette 8} [text ("completion " <> show i) | i <- [1 .. 8 :: Int]]]}

-- | The bytes of a grid's frame over a region, as a count: forcing it
-- forces the diff.
sent :: Grid -> Region -> Int
sent g r = BS.length (fst (frame Synchronized height g r))

-- | The region after a grid's first frame.
drawn :: Grid -> Region
drawn g = snd (frame Synchronized height g region)

-- | The grids and regions, forced when the environment is: painting each
-- grid forces its cells, and a frame of each over a region forces the
-- window the region holds.
data Frames = Frames Grid Region Grid Grid Region Grid

instance NFData Frames where
  rnf (Frames g r typed scrolled shortR menu) =
    rnf ([BS.length (paint x) + sent x r | x <- [g, typed, scrolled]] <> [BS.length (paint menu) + sent menu shortR])

width, height :: Word
width = 160
height = 50

grid' :: Doc -> Grid
grid' = layout Clusters (offset width)

-- | A REPL session of so many lines, laid out.
session :: Int -> Text -> Grid
session n = grid' . sessionDoc n

-- | Lines of output, mixed styles and widths, each unlike the one before, and a prompt with the input
-- typed so far and the cursor last.
sessionDoc :: Int -> Text -> Doc
sessionDoc n typed = doc (output (n - 1) <> [input typed])

output :: Int -> [Line]
output n =
  [ Line
      [ Run prompt (show i <> "> "),
        Run plain (unwords (take 9 (drop (i `mod` 9) (cycle (words "the quick brown fox jumps over the lazy dog,")))) <> " "),
        Run plain {foreground = Palette 4} "caf\x00E9 \x6F22\x5B57 \x1F44D\x1F3FD",
        Run plain " and the rest of a long line of output"
      ]
  | i <- [1 .. n]
  ]

input :: Text -> Line
input typed = Line [Run prompt ">>> ", Run plain ("print(x." <> typed), Cursor, Run plain ")"]

prompt :: Style
prompt = plain {bold = True, foreground = Palette 2}
