-- | How an input is sent to the child (DESIGN.md §7.5): which bytes, by which
-- way, and how many lines the child is to read of it, each of which it may
-- answer with a prompt (§6.4).
module Canopy.Session.Submit
  ( SubmitStyle (..),
    Sending (..),
    sending,
    typedLines,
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

-- | What sends an input, and how many lines of it the child is to read, given
-- whether its line editor takes a paste now and whether the input is more of
-- an unfinished one, which is already inside whatever the style puts around an
-- input. A paste is one line: the child's editor takes it whole.
--
-- >>> sending Bracketed True False "a\nb"
-- ([Pasted "a\nb"],1)
-- >>> sending Bracketed False False "a\nb"
-- ([Typed "a\rb\r"],2)
-- >>> sending (Wrapped ":{" ":}") False False "a\nb"
-- ([Typed ":{\ra\rb\r:}\r"],4)
-- >>> sending BlankLineTerminated False False "if x:\n  y"
-- ([Typed "if x:\r  y\r\r"],3)
sending :: SubmitStyle -> Bool -> Bool -> Text -> ([Sending], Word)
sending style pastes more t = case style of
  Lines -> plainly t
  Bracketed
    -- A paste of nothing would be an editor's business, and Enter is not.
    | pastes && not (T.null t) -> ([Pasted t], 1)
    | otherwise -> plainly t
  Wrapped before after | several -> plainly (T.intercalate "\n" [before, t, after])
  Wrapped _ _ -> plainly t
  BlankLineTerminated | several && not (T.null (T.strip (T.takeWhileEnd (/= '\n') t))) -> plainly (t <> "\n")
  BlankLineTerminated -> plainly t
  Custom f -> let bs = f t in (map Typed bs, max 1 (sum (map ends bs)))
  Channel -> ([Framed t], 1)
  where
    several = not more && T.isInfixOf "\n" t
    plainly x = let bs = typedLines x in ([Typed bs], ends bs)
    ends = fromIntegral . BS.length . BS.filter (`BS.elem` "\r\n")

-- | A text's lines as they are typed: Enter, a carriage return, after each.
-- The line discipline makes it a line feed for a child that reads cooked lines.
--
-- >>> typedLines "a\nb"
-- "a\rb\r"
typedLines :: Text -> ByteString
typedLines t = encodeUtf8 (T.replace "\n" "\r" t <> "\r")
