{-# LANGUAGE StrictData #-}

-- | Popups (DESIGN.md §5.6): a box of lines drawn over the live region, with
-- a margin of one cell on each side in the popup's own style, so its text
-- stands off the input under it. The completion menu
-- ("Tendril.Widget.Menu") is one.
module Tendril.Widget.Popup
  ( popup,
  )
where

import Tendril.Render.Doc (Anchor, Box (..), Inline (..), Line (..))
import Tendril.Render.Style (Style)

-- | A popup at an anchor, its margins and the cells no line reaches in a
-- style, and its lines.
--
-- >>> import Tendril.Render.Doc (Anchor (..), text)
-- >>> import Tendril.Render.Style (plain)
-- >>> [[t | Run _ t <- l.inlines] | l <- (popup BelowCursor plain [text "a"]).body]
-- [[" ","a"," "]]
popup :: Anchor -> Style -> [Line] -> Box
popup at s ls =
  Box
    { anchor = at,
      fill = s,
      body = [Line ([Run s " "] <> l.inlines <> [Run s " "]) | l <- ls]
    }
