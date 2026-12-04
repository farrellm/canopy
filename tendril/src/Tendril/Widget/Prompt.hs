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
-- mode; an input of no lines is the primary prompt alone.
--
-- >>> texts (promptLines Clusters (textPrompt plain ">>> ") [text "if x:", text "  y"])
-- [">>> if x:","      y"]
-- >>> texts (promptLines Clusters (Prompt (text "> ") (Just (text ". "))) [text "a", text "b"])
-- ["> a",". b"]
promptLines :: WidthMode -> Prompt -> [Line] -> [Line]
promptLines mode p = \case
  [] -> [opening]
  l : ls -> opening <> l : map (cont <>) ls
  where
    opening = noCursor p.primary
    cont = maybe blanks noCursor p.continuation
    blanks = Line [Run plain (T.replicate (fromIntegral (fromOffset (measure mode (runs p.primary)))) " ")]
    runs l = mconcat [t | Run _ t <- l.inlines]
    noCursor l = Line [i | i@(Run _ _) <- l.inlines]
