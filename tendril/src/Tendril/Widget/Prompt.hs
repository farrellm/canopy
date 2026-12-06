{-# LANGUAGE StrictData #-}

-- | The prompt (DESIGN.md §5.6): what the live region draws before the
-- input's first line, and before each line after it.
module Tendril.Widget.Prompt
  ( Prompt (..),
    textPrompt,
    promptLines,
  )
where

import Data.Text qualified as T
import Tendril.Render.Doc (Inline (..), Line (..))
import Tendril.Render.Layout (measure, tabStop)
import Tendril.Render.Style (Style, plain)
import Tendril.Text.Width (WidthMode)

-- $setup
-- >>> import Tendril.Render.Doc (text)
-- >>> import Tendril.Render.Style (plain)
-- >>> import Tendril.Text.Width (WidthMode (..))
-- >>> let texts ls = [mconcat [t | Run _ t <- l.inlines] | l <- ls]

-- | A prompt. A cursor in either line is ignored: the cursor is the input's.
data Prompt = Prompt
  { -- | Before the input's first line.
    primary :: Line,
    -- | Before each line after it; 'Nothing' for blanks as wide as the
    -- primary prompt's last line, so the lines start in one column.
    continuation :: Maybe Line
  }
  deriving stock (Eq, Show)

-- | A prompt of one text in a style, continued by blanks.
textPrompt :: Style -> Text -> Prompt
textPrompt s t = Prompt {primary = Line [Run s t], continuation = Nothing}

-- | The input's lines, each after its prompt, drawn on a host in the width
-- mode; an input of no lines is the primary prompt alone. A tab in a prompt
-- becomes blanks to the next tab stop, as the layout draws it, so the
-- blanks of the default continuation are as wide as the primary prompt; for
-- a prompt with a line feed in it, as wide as its last line, where the input
-- starts.
--
-- >>> texts (promptLines Clusters (textPrompt plain ">>> ") [text "if x:", text "  y"])
-- [">>> if x:","      y"]
-- >>> texts (promptLines Clusters (Prompt (text "> ") (Just (text ". "))) [text "a", text "b"])
-- ["> a",". b"]
-- >>> texts (promptLines Clusters (textPrompt plain "\t> ") [text "a", text "b"])
-- ["        > a","          b"]
promptLines :: WidthMode -> Prompt -> [Line] -> [Line]
promptLines mode p = \case
  [] -> [opening]
  l : ls -> opening <> l : map (cont <>) ls
  where
    opening = expandTabs mode (noCursor p.primary)
    cont = maybe blanks (expandTabs mode . noCursor) p.continuation
    -- As wide as the prompt's last line, where the input starts.
    blanks = Line [Run plain (T.replicate (measure mode (snd (T.breakOnEnd "\n" (runs opening)))) " ")]
    runs l = mconcat [t | Run _ t <- l.inlines]
    noCursor l = Line [i | i@(Run _ _) <- l.inlines]

-- | A line drawn from the first column, each tab in it replaced by blanks to
-- the next stop, every eight columns, as the layout moves to it. A line
-- feed starts the next row at the first column again.
expandTabs :: WidthMode -> Line -> Line
expandTabs mode l = Line (snd (mapAccumL run 0 l.inlines))
  where
    run col = \case
      Run st t -> case T.splitOn "\t" t of
        piece : pieces ->
          let (col', out) = foldl' stop (past col piece, piece) pieces
           in (col', Run st out)
        [] -> (col, Run st t)
      i -> (col, i)
    stop (col, acc) piece =
      let n = tabStop col
       in (past (col + n) piece, acc <> T.replicate n " " <> piece)
    -- The column after a piece drawn from a column.
    past col piece = case T.breakOnEnd "\n" piece of
      ("", _) -> col + measure mode piece
      (_, after) -> measure mode after
