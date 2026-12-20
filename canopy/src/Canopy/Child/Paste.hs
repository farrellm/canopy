-- | What an interrupt owes a child whose bracketed paste it cut short
-- (DESIGN.md §6.2). A child that reads keys itself takes everything after
-- @ESC[200~@ as text until @ESC[201~@, an interrupt's byte included, so a
-- paste whose end was never written must be closed before that byte.
module Canopy.Child.Paste
  ( Paste (..),
    noPaste,
    afterWrite,
    owedAfter,
  )
where

import Data.ByteString qualified as BS

-- | What the writes to a terminal so far have left unfinished.
data Paste = Paste
  { -- | what would close the paste they left open; empty if none is
    owed :: !ByteString,
    -- | the start of the next marker, if they end with it: the next write
    -- may hold the rest
    partial :: !ByteString
  }
  deriving stock (Eq, Show)

-- | No paste open, and no marker begun.
noPaste :: Paste
noPaste = Paste {owed = "", partial = ""}

-- | What is left unfinished after a write, of which so many bytes were
-- written. A marker split between writes counts, as the child reads them as
-- one stream.
--
-- >>> (afterWrite (afterWrite noPaste "\ESC[20" 4) "0~abc" 5).owed
-- "\ESC[201~"
afterWrite :: Paste -> ByteString -> Int -> Paste
afterWrite p bytes written
  -- Most writes, a typed key's among them: no marker ends or begins in them.
  | BS.null p.partial && BS.notElem 0x1B bytes = p
  | otherwise = Paste {owed, partial}
  where
    stream = p.partial <> bytes
    owed = owedAfter p.owed stream (BS.length p.partial + written)
    next = if BS.null owed then opener else closer
    -- After a write cut short, what is owed finishes the marker instead.
    partial
      | written < BS.length bytes = ""
      | otherwise =
          fromMaybe "" $
            find (`BS.isSuffixOf` stream) [BS.take n next | n <- [BS.length next - 1, BS.length next - 2 .. 1]]

-- | The bytes that would close the paste left open, empty if none is, from
-- those owed before a write, the write, and how many of its bytes were
-- written. A marker cut in two is finished first, since the child is
-- waiting for the rest of it.
--
-- >>> owedAfter "" "\ESC[200~abc\ESC[201~" 8
-- "\ESC[201~"
--
-- >>> owedAfter "" "\ESC[200~abc\ESC[201~" 4
-- "0~\ESC[201~"
--
-- >>> owedAfter "" "\ESC[200~abc\ESC[201~" 15
-- ""
owedAfter :: ByteString -> ByteString -> Int -> ByteString
owedAfter owed bytes written = go (not (BS.null owed)) 0
  where
    -- No marker that begins in what was written ends after this.
    seen = BS.take (written + BS.length opener - 1) bytes
    go open from
      | BS.null match || at >= written = if open then closer else ""
      | end <= written = go (not open) end
      | otherwise = BS.drop (written - at) marker <> if open then "" else closer
      where
        marker = if open then closer else opener
        (before, match) = BS.breakSubstring marker (BS.drop from seen)
        at = from + BS.length before
        end = at + BS.length marker

-- | What begins a bracketed paste.
opener :: ByteString
opener = "\ESC[200~"

-- | What ends one, as long as 'opener'.
closer :: ByteString
closer = "\ESC[201~"
