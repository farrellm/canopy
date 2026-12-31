-- | How an input is sent to the child (DESIGN.md §7.5): which bytes, by which
-- way, and which lines the child is to read of it, each of which it may
-- echo (§7.4) and answer with a prompt (§6.4).
module Canopy.Session.Submit
  ( SubmitStyle (..),
    Sending (..),
    sending,
  )
where

import Data.ByteString qualified as BS
import Data.Text qualified as T

-- | How a profile's child is sent an input.
data SubmitStyle
  = -- | its lines, each ended as Enter ends it, on the terminal
    Lines
  | -- | a bracketed paste, then Enter, while the child's line editor takes
    -- pastes (mode 2004), and 'Lines' while it does not
    Bracketed
  | -- | an input of several lines between these two lines, such as ghci's @:{@
    -- and @:}@
    Wrapped Text Text
  | -- | an input of several lines with a blank one after it, which ends a
    -- compound statement in python's basic REPL
    BlankLineTerminated
  | -- | these writes to the terminal, for a built-in profile
    Custom (Text -> [ByteString])
  | -- | one frame on the side channel (D26)
    Channel

-- | One thing to send.
data Sending
  = -- | bytes, to the terminal
    Typed ByteString
  | -- | a text, to the terminal, as a bracketed paste that Enter follows
    Pasted Text
  | -- | a text, as a frame on the side channel
    Framed Text
  deriving stock (Eq, Show)

-- | What sends an input, and the lines that the child is to read, given
-- whether its line editor takes a paste now and whether the input is more of
-- an unfinished one, which is already inside whatever the style puts around an
-- input. A paste is one line: the child's editor takes it whole.
--
-- >>> sending Bracketed True False "a\nb"
-- ([Pasted "a\nb"],["a\nb"])
-- >>> sending Bracketed False False "a\nb"
-- ([Typed "a\rb\r"],["a","b"])
-- >>> sending (Wrapped ":{" ":}") False False "a\nb"
-- ([Typed ":{\ra\rb\r:}\r"],[":{","a","b",":}"])
-- >>> sending BlankLineTerminated False False "if x:\n  y"
-- ([Typed "if x:\r  y\r\r"],["if x:","  y",""])
sending :: SubmitStyle -> Bool -> Bool -> Text -> ([Sending], [Text])
sending style pastes more t = case style of
  Lines -> plainly t
  Bracketed
    -- A paste of nothing would be an editor's business, and Enter is not.
    | pastes && not (T.null t) -> ([Pasted t], [t])
    | otherwise -> plainly t
  Wrapped before after -> plainly (if several then T.intercalate "\n" [before, t, after] else t)
  BlankLineTerminated -> plainly (if several && not (T.null (T.strip (T.takeWhileEnd (/= '\n') t))) then t <> "\n" else t)
  Custom f -> let bs = f t in (map Typed bs, typed (BS.concat bs))
  Channel -> ([Framed t], [t])
  where
    several = not more && T.isInfixOf "\n" t
    plainly x = ([Typed (typedLines x)], T.splitOn "\n" x)
    -- What is after the last line's end is no line yet.
    typed bs = let ls = T.splitOn "\r" (T.replace "\n" "\r" (decodeUtf8 bs)) in if length ls > 1 then take (length ls - 1) ls else ls

-- | A text's lines as they are typed: Enter, a carriage return, after each.
-- The line discipline makes it a line feed for a child that reads cooked lines.
typedLines :: Text -> ByteString
typedLines t = encodeUtf8 (T.replace "\n" "\r" t <> "\r")
