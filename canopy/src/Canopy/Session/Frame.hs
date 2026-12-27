-- | Cutting the child's output at its OSC 133 marks (DESIGN.md §7.3).
--
-- A block's content is what the child's terminal shows at the mark that ends
-- it, and the bytes after that mark, which may clear the screen, often come
-- in the same read. So output is fed to the terminal in slices that end where
-- a mark does, and what a mark asks for is done before the next slice.
--
-- Only 'cut' decides where a slice ends; the terminal parses the marks. A cut
-- anywhere is harmless, since a sequence may be split across feeds (§4.5), so
-- one made at bytes that only look like a mark costs a feed and no more.
module Canopy.Session.Frame
  ( Scan,
    scanStart,
    cut,
  )
where

import Data.ByteString qualified as BS

-- | How much of a mark the output so far ends with, since a read may end
-- inside one.
data Scan
  = -- | this many bytes of a mark's introducer
    Introducer Int
  | -- | the introducer, and not yet the mark's end
    InMark
  deriving stock (Eq, Show)

-- | At the start of the child's output.
scanStart :: Scan
scanStart = Introducer 0

-- | What a mark starts with.
introducer :: ByteString
introducer = "\ESC]133;"

-- | The output up to and including the first mark's end, or all of it if no
-- mark ends in it; what is left; and the scan to go on with.
--
-- >>> let (a, b, _) = cut scanStart "1\r\n\ESC]133;D;0\a\ESC[2J" in (a, b)
-- ("1\r\n\ESC]133;D;0\a","\ESC[2J")
cut :: Scan -> ByteString -> (ByteString, ByteString, Scan)
cut s0 bs = go s0 0
  where
    go s i = case s of
      -- The terminal ends the sequence, and reports the mark, at the first
      -- of these. For ST that is its ESC, which may start the next mark too.
      InMark -> case BS.findIndex (`BS.elem` "\a\ESC\CAN\SUB") (BS.drop i bs) of
        Nothing -> (bs, "", InMark)
        Just n ->
          let end = i + n + 1
              (now, rest) = BS.splitAt end bs
           in (now, rest, Introducer (if BS.isSuffixOf "\ESC" now then 1 else 0))
      Introducer 0 -> case BS.elemIndex esc (BS.drop i bs) of
        Nothing -> (bs, "", scanStart)
        Just n -> go (Introducer 1) (i + n + 1)
      Introducer n
        | n == BS.length introducer -> go InMark i
        | otherwise -> case BS.indexMaybe bs i of
            Nothing -> (bs, "", s)
            Just b
              | Just b == BS.indexMaybe introducer n -> go (Introducer (n + 1)) (i + 1)
              | b == esc -> go (Introducer 1) (i + 1)
              | otherwise -> go scanStart (i + 1)
    esc = 0x1B
