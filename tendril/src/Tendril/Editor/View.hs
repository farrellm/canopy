{-# LANGUAGE StrictData #-}

-- | The renderer (DESIGN.md §5.6, §5.8): the editor's state drawn as the
-- live region's 'Doc', a second pure function beside 'Tendril.Editor.step'.
--
-- The input is drawn after its prompt ("Tendril.Widget.Prompt"), each line
-- after the first after the continuation, in the styles the @highlight@
-- plug-in gives it, with the selection and the diagnostic's range drawn
-- over them. After the cursor, at the end of the input, comes the hint
-- ("Tendril.Widget.Hint"); below the input, the diagnostic's message or the
-- history search's line ("Tendril.Widget.Search"); and below the cursor the
-- completion menu ("Tendril.Widget.Menu"). While a search is under way the
-- input's place shows the match, the text searched for marked in it.
--
-- The renderer measures only the prompt and the menu's columns, in the
-- host's width mode, which it is given: the layout ("Tendril.Render.Layout")
-- does the rest, at the host's width.
module Tendril.Editor.View
  ( Theme (..),
    defaultTheme,
    view,
    viewMasked,
    submitted,
    inputLines,
  )
where

import Data.List qualified as List
import Data.Text qualified as T
import Tendril.Edit.Selection (region)
import Tendril.Editor (Diag (..), EditorState, Plugins (..), Span (..))
import Tendril.Render.Doc (Doc (..), Inline (..), Line (..), withoutCursor)
import Tendril.Render.Style (Color (..), Style (..), Underline (..), plain)
import Tendril.Text.Units (Offset, Range, Unit (..), fromOffset, offset, range)
import Tendril.Text.Width (WidthMode)
import Tendril.Widget.Hint (Hint, ghost)
import Tendril.Widget.Menu (MenuStyle (..), menuBox)
import Tendril.Widget.Prompt (Prompt, promptLines)
import Tendril.Widget.Prompt qualified as Prompt
import Tendril.Widget.Search (searchLine, showing)

-- $setup
-- >>> let texts ls = [[t | Run _ t <- l.inlines] | l <- ls]

-- | How the live region looks.
data Theme = Theme
  { -- | The prompt.
    prompt :: Prompt,
    -- | The hint after the cursor.
    hint :: Style,
    -- | The selected text, in place of its own style.
    selection :: Style,
    -- | The colour of the curly underline under the diagnostic's range.
    problem :: Color,
    -- | The diagnostic's message, below the input.
    diagnostic :: Style,
    -- | The completion menu.
    menu :: MenuStyle,
    -- | The text searched for, in the match shown.
    match :: Style,
    -- | The history search's label, below the input.
    searchLabel :: Style
  }
  deriving stock (Eq, Show)

-- | A bold @> @ prompt, a faint grey hint (the palette's 8, so a host that
-- ignores faint still sets it apart from the input), the selection in inverse video, the
-- diagnostic in red, the menu on grey (the palette's 8) with the chosen
-- candidate in inverse video, and the text searched for underlined.
defaultTheme :: Theme
defaultTheme =
  Theme
    { prompt = Prompt.textPrompt plain {bold = True} "> ",
      hint = plain {faint = True, foreground = Palette 8},
      selection = plain {inverse = True},
      problem = Palette 1,
      diagnostic = plain {foreground = Palette 1},
      menu =
        MenuStyle
          { item = grey,
            chosen = plain {inverse = True, bold = True},
            itemDetail = grey {faint = True},
            chosenDetail = plain {inverse = True}
          },
      match = plain {underline = Single, bold = True},
      searchLabel = plain {faint = True}
    }
  where
    grey = plain {background = Palette 8}

-- | The live region, for a host in the width mode.
view :: WidthMode -> Plugins -> Theme -> EditorState app -> Doc
view mode p th s =
  Doc
    { lines = promptLines mode th.prompt body <> below,
      boxes = [menuBox mode th.menu m | Just m <- [s.menu]]
    }
  where
    body = fromMaybe (inputText p s (selected <> problem) after) (matchShown th s)
    selected = [(r, const th.selection) | Just r <- [region s.state.selection], r.start /= r.end]
    problem = [(r, \st -> st {underline = Curly, underlineColor = th.problem}) | Just d <- [s.diagnostic], Just r <- [d.at]]
    after = [ghost th.hint h | Just h <- [s.hint :: Maybe Hint]]
    below = case s.search of
      Just se -> [searchLine th.searchLabel se]
      Nothing -> [Line [Run th.diagnostic d.message] | Just d <- [s.diagnostic]]

-- | 'view', for an input that must not be read, such as a password: a star
-- for each character of it, and nothing that is made from its text (no
-- highlighting, selection, hint, diagnostic or menu). A history search's
-- match is shown as it is, since it was entered before. A search with no
-- match to show leaves the stars in place.
viewMasked :: WidthMode -> Theme -> EditorState app -> Doc
viewMasked mode th s =
  Doc
    { lines = promptLines mode th.prompt (fromMaybe masked (matchShown th s)) <> [searchLine th.searchLabel se | Just se <- [s.search]],
      boxes = []
    }
  where
    masked = inputLines (T.map (\c -> if c == '\n' then c else '*') (toText s.state.buffer)) [] [] s.state.cursor []

-- | The match that a history search shows in the input's place, if it has one,
-- with the text searched for marked in it.
matchShown :: Theme -> EditorState app -> Maybe [Line]
matchShown th s = do
  se <- s.search
  (m, at) <- showing se
  let end = offset (fromOffset at + fromIntegral (T.length se.needle))
  pure (inputLines m [] [(range at end, const th.match)] at [])

-- | The input as it is submitted, and stays on the host: its prompt and
-- text, highlighted as 'view' draws them, with no cursor, selection, hint,
-- menu, search or message.
submitted :: WidthMode -> Plugins -> Theme -> EditorState app -> Doc
submitted mode p th s =
  Doc
    { lines = map withoutCursor (promptLines mode th.prompt (inputText p s [] [])),
      boxes = []
    }

-- | The input's text, highlighted, with these overlays and the inlines
-- after it.
inputText :: Plugins -> EditorState app -> [(Range 'CodePoint, Style -> Style)] -> [Inline] -> [Line]
inputText p s overlays = inputLines (toText b) (p.highlight s.revision b) overlays s.state.cursor
  where
    b = s.state.buffer

-- | A text's lines, styled: the spans give the text its styles (where none
-- does, it is 'plain'), each overlay then changes the style of what it
-- covers, the later ones last, the cursor is marked, and the inlines after
-- come after the end of the text, wherever the cursor is. A span out of
-- order, or past the text, is cut to what is left of it.
--
-- >>> import Tendril.Render.Style (plain)
-- >>> texts (inputLines "ab\ncd" [] [(range (offset 1) (offset 4), id)] (offset 4) [Run plain "!"])
-- [["a","b"],["c","d","!"]]
inputLines :: Text -> [Span] -> [(Range 'CodePoint, Style -> Style)] -> Offset 'CodePoint -> [Inline] -> [Line]
inputLines t spans overlays x after = splitLines (go t pieces)
  where
    n = fromIntegral (T.length t) :: Word
    cuts = List.nub (List.sort (fromOffset x : concat [[fromOffset r.start, fromOffset r.end] | (r, _) <- overlays]))
    pieces = concatMap (cutAt cuts) (based spans)
    -- The spans' runs, from 0 to the end, plain between them.
    based = fill 0 . map (\sp -> (fromOffset sp.over.start, fromOffset sp.over.end, sp.style))
    fill at = \case
      [] -> [(at, n, plain) | at < n]
      (a0, e0, st) : rest ->
        let a = max at (min a0 n)
            e = min e0 n
         in if e <= a
              then fill at rest
              else [(at, a, plain) | at < a] <> [(a, e, st)] <> fill e rest
    cutAt cs (a, e, st) =
      let inner = [c | c <- cs, c > a, c < e]
       in zipWith (\a' e' -> (a', e', st)) (a : inner) (inner <> [e])
    styleAt a e st = foldl' (\acc (r, f) -> if fromOffset r.start <= a && e <= fromOffset r.end then f acc else acc) st overlays
    xw = fromOffset x
    go rest [] = [Cursor | xw >= n] <> after <> [Run plain rest | not (T.null rest)]
    go rest ((a, e, st) : more) =
      let (here, rest') = T.splitAt (fromIntegral (e - a)) rest
       in [Cursor | a == xw] <> [Run (styleAt a e st) here] <> go rest' more

-- | Inlines as lines, broken at each line feed in a run.
splitLines :: [Inline] -> [Line]
splitLines = go []
  where
    go acc = \case
      [] -> [Line (reverse acc)]
      Cursor : rest -> go (Cursor : acc) rest
      Run st txt : rest -> case T.splitOn "\n" txt of
        [] -> go acc rest
        l0 : more -> breaks (keep st l0 acc) st more rest
    breaks acc st more rest = case more of
      [] -> go acc rest
      l : more' -> Line (reverse acc) : breaks (keep st l []) st more' rest
    keep st txt acc = if T.null txt then acc else Run st txt : acc
