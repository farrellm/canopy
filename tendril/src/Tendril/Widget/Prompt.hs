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
import Tendril.Render.Layout (measure)
import Tendril.Render.Style (Style, plain)
import Tendril.Text.Units (fromOffset)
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
    -- primary prompt, so the lines start in one column.
    continuation :: Maybe Line
  }
  deriving stock (Eq, Show)

-- | A prompt of one text in a style, continued by blanks.
textPrompt :: Style -> Text -> Prompt
textPrompt s t = Prompt {primary = Line [Run s t], continuation = Nothing}

-- | The input's lines, each after its prompt, drawn on a host in the width
-- mode; an input of no lines is the primary prompt alone. A tab in a prompt
-- becomes blanks to the next tab stop, as the layout draws it, so the
-- blanks of the default continuation are as wide as the primary prompt.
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
    blanks = Line [Run plain (T.replicate (fromIntegral (fromOffset (measure mode (runs opening)))) " ")]
    runs l = mconcat [t | Run _ t <- l.inlines]
    noCursor l = Line [i | i@(Run _ _) <- l.inlines]

-- | A line drawn from the first column, each tab in it replaced by blanks to
-- the next stop, every eight columns, as the layout moves to it.
expandTabs :: WidthMode -> Line -> Line
expandTabs mode l = Line (snd (mapAccumL run 0 l.inlines))
  where
    run col = \case
      Run st t -> case T.splitOn "\t" t of
        piece : pieces ->
          let (col', out) = foldl' stop (col + width piece, piece) pieces
           in (col', Run st out)
        [] -> (col, Run st t)
      i -> (col, i)
    stop (col, acc) piece =
      let n = 8 - col `mod` 8
       in (col + n + width piece, acc <> T.replicate n " " <> piece)
    width :: Text -> Int
    width = fromIntegral . fromOffset . measure mode
