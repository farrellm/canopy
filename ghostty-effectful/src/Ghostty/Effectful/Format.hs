-- | Formatting what a terminal holds as plain text, VT sequences or HTML
-- (DESIGN.md §4.8): the whole active screen, or a range of it.
--
-- The output is bytes in every format: UTF-8 text for 'Plain' and 'Html',
-- and a VT stream for 'Vt', which redraws the content with its styles and
-- hyperlinks when written to a terminal. A format reads the terminal as it
-- is at the call; nothing is kept between calls.
--
-- > txt  <- format t (formatOptions Plain)
-- > rows <- formatRange t (formatOptions Html) (WholeRows @'Grid 10 20)
module Ghostty.Effectful.Format
  ( -- * Formatting
    format,
    formatRange,

    -- * Ranges
    Range (..),

    -- * Row ends
    RowEnd (..),
    rowEnd,
    rowWraps,

    -- * Options
    Format (..),
    FormatOptions (..),
    formatOptions,
    TerminalExtras (..),
    noTerminalExtras,
    ScreenExtras (..),
    noScreenExtras,
  )
where

import Effectful (Eff, (:>))
import Ghostty.Effectful.Internal.Effect (Ghostty, ownedIO)
import Ghostty.Effectful.Internal.Format
  ( Format (..),
    FormatOptions (..),
    Range (..),
    RowEnd (..),
    ScreenExtras (..),
    TerminalExtras (..),
    formatOptions,
    formatTerminal,
    formatTerminalRange,
    noScreenExtras,
    noTerminalExtras,
    readRowEnd,
    readRowWraps,
  )
import Ghostty.Effectful.Internal.Terminal (Terminal)
import Ghostty.Effectful.Point (KnownCoord, Point)

-- | The terminal's active screen, scrollback included.
format :: (Ghostty :> es) => Terminal s -> FormatOptions -> Eff es ByteString
format t o =
  ownedIO "format" (formatTerminal t o)

-- | A range of the terminal's active screen; 'Nothing' if either end is
-- outside the range's coordinate system.
formatRange :: (Ghostty :> es, KnownCoord c) => Terminal s -> FormatOptions -> Range c -> Eff es (Maybe ByteString)
formatRange t o r =
  ownedIO "formatRange" (formatTerminalRange t o r)

-- | How the row of a point ends, for a caller that formats a terminal in
-- parts, a few rows at a time: 'Nothing' if the point is outside its
-- coordinate system. Two parts are one line if the first ends in a
-- soft-wrapped row. And a range that ends at a column left empty for a wide
-- character ('wideNext') has that character, which is in the row below, so
-- the first part ends a column sooner, or both have it when lines are
-- unwrapped.
rowEnd :: (Ghostty :> es, KnownCoord c) => Terminal s -> Point c -> Eff es (Maybe RowEnd)
rowEnd t p =
  ownedIO "rowEnd" (readRowEnd t p)

-- | Whether the row of a point is soft-wrapped, as 'rowEnd' says, for a caller
-- that asks it of many rows and needs no more: 'Nothing' if the point is
-- outside its coordinate system.
rowWraps :: (Ghostty :> es, KnownCoord c) => Terminal s -> Point c -> Eff es (Maybe Bool)
rowWraps t p =
  ownedIO "rowWraps" (readRowWraps t p)
