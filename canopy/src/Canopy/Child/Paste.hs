-- | What an interrupt owes a child whose bracketed paste it cut short
-- (DESIGN.md §6.2). A child that reads keys itself takes everything after
-- @ESC[200~@ as text until @ESC[201~@, an interrupt's byte included, so a
-- paste whose end was never written must be closed before that byte.
module Canopy.Child.Paste
  ( owedAfter,
  )
where

import Data.ByteString qualified as BS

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
