{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE StrictData #-}

-- | What the host shows (DESIGN.md §8.3): a pure function of the model and of
-- the rows of the child's terminal that belong to it. The live region is the
-- running output that can still change, then the inputs that wait for the
-- child, then the line editor. What can no longer change is printed above it
-- as it is captured, and never drawn here again.
module Canopy.App.View
  ( view,

    -- * The child's rows
    Showing (..),
    showing,
    ChildFrame,
    newChildFrame,
    noChildFrame,
    rowLine,
  )
where

import Canopy.App.Model (ChildState (..), Model (..), Progress (..), Queued (..), Settings (..), Submission (..))
import Canopy.Session.Frame qualified as Frame
import Data.List (dropWhileEnd)
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.Vector (Vector)
import Ghostty.Effectful.Cell (Cell (..), CellWidth (..), Hyperlink (..))
import Ghostty.Effectful.Color (Palette, paletteColor, paletteColors)
import Ghostty.Effectful.Color qualified as G
import Ghostty.Effectful.Style qualified as G
import Tendril.Editor.View qualified as Editor
import Tendril.Render.Doc (Doc (..), Inline (..), Line (..))
import Tendril.Render.Style (Color (..), Style (..), Underline (..), plain)

-- | How much of the child's screen is output to draw, from the commit
-- watermark on.
data Showing
  = -- | none: it is a prompt, or there is no child
    Hidden
  | -- | up to the cursor. A program at its prompt may draw to the right of
    -- the cursor, or below it, what is part of the prompt
    ToCursor
  | -- | up to the last row that holds anything: a program that draws several
    -- rows moves its cursor up among them
    ToLast
  deriving stock (Eq, Show)

-- | What to draw of the child's screen.
showing :: Model -> Showing
showing m = case m.child of
  Starting _ -> ToLast
  Ready _ -> unlessPrompt ToCursor
  Busy sub _ -> case sub.progress of
    Sent -> if Frame.awaitingPromptEnd m.marks then Hidden else ToLast
    Running -> ToLast
    Finished -> unlessPrompt ToCursor
  Continuing _ -> Hidden
  Exited _ -> Hidden
  where
    unlessPrompt s = if Frame.drawingPrompt m.marks then Hidden else s

-- | The child's rows to draw, copied from its terminal for one frame. An
-- argument of 'view' and not part of the model, so no frame's cells are kept
-- there (D25).
data ChildFrame = ChildFrame
  { -- | the rows, top to bottom, the first from the watermark's column
    rows :: [Vector Cell],
    -- | the palette they are drawn with
    palette :: Palette,
    -- | the palette the child's terminal started with
    basePalette :: Palette,
    -- | the first entry of the palette with each colour. Lazy: few frames have
    -- a cell that asks
    entries :: ~(Map G.Rgb Word8)
  }

-- | A frame of these rows, with the palette they are drawn with and the one
-- the child's terminal started with.
newChildFrame :: [Vector Cell] -> Palette -> Palette -> ChildFrame
newChildFrame rows palette basePalette =
  ChildFrame {rows, palette, basePalette, entries = Map.fromListWith min (zip (paletteColors palette) [0 ..])}

-- | A frame with no rows, for a child that has this palette.
noChildFrame :: Palette -> ChildFrame
noChildFrame p = newChildFrame [] p p

-- | The live region: the child's rows, the inputs that wait and the editor,
-- while the session runs; nothing once it is over.
view :: Model -> ChildFrame -> Maybe Doc
view m f
  | m.done = Nothing
  | otherwise = case m.child of
      Exited _ -> Nothing
      Starting _ -> shown
      Ready _ -> shown
      Busy _ _ -> shown
      Continuing _ -> shown
  where
    editor = Editor.view m.settings.widthMode m.settings.plugins m.settings.theme m.editor
    waiting = concat [d.lines | QueuedInput _ d <- toList m.queued]
    shown = Just editor {lines = map (rowLine f) f.rows <> waiting <> editor.lines}

-- | A row of the child's screen as a line: its cells' text in their styles,
-- without the blank ones at its end.
rowLine :: ChildFrame -> Vector Cell -> Line
rowLine f = Line . runs . dropWhileEnd blank . mapMaybe piece . toList
  where
    blank (t, s) = t == " " && s == plain
    runs = \case
      [] -> []
      (t, s) : more ->
        let (same, rest) = span ((== s) . snd) more
         in Run s (T.concat (t : map fst same)) : runs rest
    piece c = case c.width of
      SpacerTail -> Nothing
      Narrow -> Just (if T.null c.text then " " else c.text, cellStyle f c)
      Wide -> Just (c.text, cellStyle f c)
      SpacerHead -> Just (" ", cellStyle f c)

-- | A cell's style on the host. An entry of the palette that the child has
-- not changed stays an entry of the host's palette, which is the user's
-- theme; one it has changed is the colour it set.
cellStyle :: ChildFrame -> Cell -> Style
cellStyle f c =
  plain
    { foreground = color c.style.foreground,
      background = case (c.style.background, c.background) of
        -- A cell erased with a background holds the colour alone, resolved.
        (G.DefaultColor, Just rgb) -> maybe (direct rgb) (color . G.PaletteColor) (Map.lookup rgb f.entries)
        (named, _) -> color named,
      underlineColor = color c.style.underlineColor,
      bold = c.style.bold,
      faint = c.style.faint,
      italic = c.style.italic,
      underline = case c.style.underline of
        G.NoUnderline -> NoUnderline
        G.SingleUnderline -> Single
        G.DoubleUnderline -> Double
        G.CurlyUnderline -> Curly
        G.DottedUnderline -> Dotted
        G.DashedUnderline -> Dashed,
      blink = c.style.blink,
      inverse = c.style.inverse,
      invisible = c.style.invisible,
      strikethrough = c.style.strikethrough,
      overline = c.style.overline,
      link = c.hyperlink >>= (.uri)
    }
  where
    color = \case
      G.DefaultColor -> Default
      G.RgbColor rgb -> direct rgb
      G.PaletteColor n
        | paletteColor f.palette n == paletteColor f.basePalette n -> Palette n
        | otherwise -> direct (paletteColor f.palette n)
    direct rgb = Rgb rgb.red rgb.green rgb.blue
