{-# LANGUAGE StrictData #-}

-- | The start of a line of output whose end has not come (DESIGN.md §7.3,
-- D53). What is printed on the host ends in a line break, so a line that has
-- scrolled away in part is held here until the rest has, or nothing will
-- continue it. Without that the host would keep breaks the program never
-- wrote.
module Canopy.Session.Line
  ( Unended,
    noLine,
    addPiece,
    endLine,
    lineLimit,
  )
where

import Canopy.Session.Block (Piece (..))
import Data.ByteString qualified as BS

-- $setup
-- >>> :set -XOverloadedStrings

-- | The start of a line, or nothing.
data Unended = Unended
  { -- | its pieces, the last first: joining each to those before would copy
    -- the line for each
    parts :: [ByteString],
    -- | how many bytes they are
    size :: Int
  }

-- | Nothing is held.
noLine :: Unended
noLine = Unended {parts = [], size = 0}

-- | The most of one line that is held, in bytes. A longer one is broken there,
-- so that a program that never ends its line does not grow canopy without
-- bound.
lineLimit :: Int
lineLimit = 1_048_576

-- | Take the next piece of output: what is to be printed now, oldest first,
-- each with a line break after it, and what is held.
--
-- >>> let (now1, h1) = addPiece (Piece "ab" True False) noLine
-- >>> let (now2, h2) = addPiece (Piece "cd\r\nef" False True) h1
-- >>> (now1, now2, endLine h2)
-- ([],["abcd\r\nef"],Nothing)
--
-- One that does not continue it leaves it as it is:
--
-- >>> fst (addPiece (Piece "new" False False) h1)
-- ["ab","new"]
addPiece :: Piece -> Unended -> ([ByteString], Unended)
addPiece p h
  | p.wraps && line.size < lineLimit = (before, line)
  | otherwise = (before <> maybeToList (endLine line), noLine)
  where
    (before, start)
      | p.continues = ([], h)
      | otherwise = (maybeToList (endLine h), noLine)
    line = Unended {parts = p.vt : start.parts, size = start.size + BS.length p.vt}

-- | What is held, to be printed as it is, since nothing will continue it.
endLine :: Unended -> Maybe ByteString
endLine h
  | null h.parts = Nothing
  | otherwise = Just (BS.concat (reverse h.parts))
