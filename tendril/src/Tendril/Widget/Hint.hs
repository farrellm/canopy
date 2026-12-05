{-# LANGUAGE StrictData #-}

-- | The hint (DESIGN.md §5.5, §8.1): text the application suggests after the
-- input, drawn greyed as fish draws its autosuggestions, and taken into the
-- input whole or a word at a time.
--
-- The editor asks for a hint whenever the text changes ('Tendril.Editor's
-- @WantHint@), keeps the answer for the text it was made for, and shows it
-- after the end of the input wherever the cursor is, as fish shows a
-- suggestion; only a motion forward from the end takes it.
module Tendril.Widget.Hint
  ( Hint (..),
    ghost,
    firstWord,
  )
where

import Data.Text qualified as T
import Tendril.Edit.Motion (Motion (..), Target (..), target)
import Tendril.Render.Doc (Inline (..))
import Tendril.Render.Style (Style)
import Tendril.Text.Buffer (fromText)
import Tendril.Text.Units (fromOffset, offset)

-- | Text to show after the cursor, greyed, as a suggestion.
newtype Hint = Hint Text
  deriving stock (Eq, Show)

-- | The hint as the renderer draws it after the cursor, in its style.
ghost :: Style -> Hint -> Inline
ghost s (Hint t) = Run s t

-- | The hint's text up to the end of its first word, as
-- @'Move' 'NextWord'@ would take the cursor over it: what M-f takes of it.
--
-- >>> firstWord (Hint " foo bar")
-- " foo"
-- >>> firstWord (Hint "(x)")
-- "(x"
firstWord :: Hint -> Text
firstWord (Hint t) = T.take (fromIntegral (fromOffset p)) t
  where
    p = (target (fromText t) Nothing (offset 0) NextWord).position
