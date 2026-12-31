{-# LANGUAGE StrictData #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE UndecidableInstances #-}

-- | The child's echo of an input (DESIGN.md §7.4): what is expected of it, and
-- where in the child's output it ends, which is where the input's own output
-- starts if no mark says so (§7.3).
--
-- Canopy has drawn the input, so its echo is noise. It is found by what the
-- child's terminal shows once the child ends a line: the text that was sent.
-- A line editor draws that in its own way (colours, movements, wraps of its
-- own), which is why the terminal's text is compared and not the child's bytes,
-- and why blanks and line breaks are left out of it. Where a profile knows what
-- the child's editor writes as it gives an input up, that is the end.
--
-- Only the next line's echo is looked for, and only from a prompt on. What
-- does not start as the echo would is not one, and nothing is looked for until
-- the next prompt.
module Canopy.Session.Echo
  ( EchoPolicy (..),

    -- * What is expected
    Echoes,
    Expected (..),
    Ending (..),
    noEchoes,
    expecting,
    ofLines,
    andThen,
    atPrompt,
    muted,
    awaited,
    overdue,
    late,

    -- * Finding its end
    stopAt,
    fed,
    bySequence,
    Heard (..),
    heard,
    begun,
    ended,
    outgrownBy,
  )
where

import Data.ByteString qualified as BS
import Data.Char (isSpace)
import Data.Text qualified as T
import Optics (makeFieldLabelsNoPrefix, (.~))

-- | How a profile's child echoes an input.
data EchoPolicy
  = -- | not at all: it is sent on a side channel
    NoEcho
  | -- | as the line discipline does, which is had not to: the child reads
    -- cooked lines from its terminal. One that turns out to read keys there is
    -- taken for 'ChildEditorEchoes'
    CookedChild
  | -- | itself, in its own line editor; with what that writes at the end of an
    -- input, if it is known. A child that reads cooked lines, which the line
    -- discipline echoes, is one too
    ChildEditorEchoes (Maybe ByteString)
  deriving stock (Eq, Show)

-- | A line that was sent, whose echo is to come.
data Expected = Expected
  { -- | the line
    input :: Text,
    -- | what its echo shows: the line, or nothing where only its end is echoed
    shows :: Text
  }
  deriving stock (Eq, Show)

-- | What the end of a line's echo is told by.
data Ending
  = -- | the text on the child's terminal, whenever the child ends a line; and
    -- whether the lines after it may be echoed at once, as the line discipline
    -- does, and not only at a prompt each
    ByText Bool
  | -- | these bytes
    BySequence ByteString
  deriving stock (Eq, Show)

-- | The echoes that are to come, oldest first.
data Echoes = Echoes
  { lines :: [Expected],
    ending :: Ending,
    -- | whether the next one may be what the child writes now
    listening :: Bool,
    -- | whether the child has gone quiet with the next one still to come
    waited :: Bool,
    -- | the last of what the terminal was fed since the prompt, which may have
    -- the start of what ends it
    before :: ByteString
  }
  deriving stock (Eq, Show)

makeFieldLabelsNoPrefix ''Echoes

-- | None.
noEchoes :: Echoes
noEchoes = Echoes {lines = [], ending = ByText False, listening = False, waited = False, before = ""}

-- | The echoes of these lines. Nothing is expected of a very long input: each
-- line that the child ends would be compared with it.
expecting :: Ending -> [Expected] -> Echoes
expecting how ls
  | sum (map (T.length . (.shows)) ls) > 16384 = noEchoes
  | otherwise = noEchoes {lines = ls, ending = how, listening = True}

-- | The echoes of these lines, typed at the terminal of a child that echoes so
-- and that reads cooked lines there now, or not.
--
-- >>> ofLines CookedChild False ["a"] == ofLines (ChildEditorEchoes Nothing) False ["a"]
-- True
ofLines :: EchoPolicy -> Bool -> [Text] -> Echoes
ofLines policy linesNow ls = case policy of
  NoEcho -> noEchoes
  CookedChild
    -- The end of a line is echoed once the child has read the one before,
    -- which may still run then (regression 179).
    | linesNow -> expecting (ByText True) [Expected l "" | l <- ls]
    | otherwise -> asTyped (ByText False)
  -- The line discipline echoes every line as it is sent.
  ChildEditorEchoes Nothing -> asTyped (ByText linesNow)
  ChildEditorEchoes (Just end) -> asTyped (BySequence end)
  where
    asTyped how = expecting how [Expected l l | l <- ls]

-- | These after those.
andThen :: Echoes -> Echoes -> Echoes
andThen new old = new {lines = old.lines <> new.lines}

-- | The child is at a new prompt with so many lines left to read, the last of
-- those sent, and echoes the first of them next.
atPrompt :: Word -> Echoes -> Echoes
atPrompt left e = e {lines = drop (length e.lines - fromIntegral left) e.lines, listening = True, waited = False, before = ""}

-- | What the child writes now is no echo, until the next prompt.
muted :: Echoes -> Echoes
muted = #listening .~ False

-- | Whether what the child writes now may be an echo.
awaited :: Echoes -> Bool
awaited e = e.listening && not (null e.lines)

-- | The child has gone quiet. An echo that is still to come may yet, but what
-- the child has written is to be shown: it may be a question.
late :: Echoes -> Echoes
late = #waited .~ True

-- | Whether it has.
overdue :: Echoes -> Bool
overdue = (.waited)

-- | How much of what the child writes next is up to where the echo may end:
-- the end of a line, or the bytes that end it.
--
-- >>> stopAt (expecting (ByText False) [Expected "a" "a"]) "a\r\n1\r\n"
-- Just 3
-- >>> stopAt (expecting (BySequence "\ESC>") [Expected "a" "a"]) "a\r\n\ESC>1"
-- Just 5
stopAt :: Echoes -> ByteString -> Maybe Int
stopAt e bs = viaNonEmpty (foldl' min maxBound) (mapMaybe endOf (stops e))
  where
    -- It may have started in what was fed before.
    endOf s = across s <|> within s
    within s = let (a, b) = BS.breakSubstring s bs in (BS.length a + BS.length s) <$ guard (not (BS.null b))
    across s =
      let had = BS.takeEnd (BS.length s - 1) e.before
          (a, b) = BS.breakSubstring s (had <> BS.take (BS.length s - 1) bs)
       in (BS.length a + BS.length s - BS.length had) <$ guard (not (BS.null b))

-- | What may end the echo. NEL ends a line as a line feed does.
stops :: Echoes -> [ByteString]
stops e = case e.ending of
  ByText _ -> ["\n", "\ESCE"]
  BySequence s -> [s | not (BS.null s)]

-- | The child's terminal was fed this. What is kept of it is a copy, or it
-- would keep all of what was read with it.
fed :: ByteString -> Echoes -> Echoes
fed bs e = e {before = BS.copy (BS.takeEnd longest (BS.takeEnd longest e.before <> BS.takeEnd longest bs))}
  where
    longest = foldl' max 0 (map BS.length (stops e)) - 1

-- | Whether where 'stopAt' stops is the end, whatever the terminal shows.
bySequence :: Echoes -> Bool
bySequence e = case e.ending of
  ByText _ -> False
  BySequence _ -> True

-- | What the child has written so far, once it ended a line.
data Heard
  = -- | the start of the echo, or nothing yet
    Unfinished
  | -- | the whole of it
    Whole
  | -- | something else
    Other
  deriving stock (Eq, Show)

-- | What this text is, which the child's terminal has shown from the prompt's
-- end to the cursor. It is all of a paste that ends in blank lines only once it
-- has as many line breaks: bash draws a paste twice, and the first time it has
-- its text before Enter is read (regression 177).
--
-- >>> let e = expecting (ByText False) [Expected "f x" "f x"]
-- >>> map (`heard` e) ["", "f", "f  x", "f x1", "1"]
-- [Unfinished,Unfinished,Whole,Other,Other]
heard :: Text -> Echoes -> Heard
heard t e = case e.lines of
  [] -> Other
  next : _
    | got == want && breaks t >= breaks next.shows -> Whole
    | got `T.isPrefixOf` want -> Unfinished
    | otherwise -> Other
    where
      want = visible next.shows
  where
    got = visible t
    breaks = T.count "\n"

-- | Whether this text starts as the next echo does, though it may not be the
-- whole of it, or may have more after it.
--
-- >>> let e = expecting (ByText False) [Expected "f x" "f x"]
-- >>> map (`begun` e) ["", "f", "f x  right", "1"]
-- [False,True,True,False]
begun :: Text -> Echoes -> Bool
begun t e = case e.lines of
  [] -> False
  next : _ -> not (T.null got) && not (T.null want) && (got `T.isPrefixOf` want || want `T.isPrefixOf` got)
    where
      want = visible next.shows
  where
    got = visible t

-- | A text without its blanks and line breaks.
visible :: Text -> Text
visible = T.filter (not . isSpace)

-- | The next echo has ended: whose it was, and what is still to come.
ended :: Echoes -> (Text, Echoes)
ended e = case e.lines of
  [] -> ("", e)
  next : rest -> (next.input, e {lines = rest, listening = atOnce, waited = False, before = ""})
  where
    atOnce = case e.ending of
      ByText more -> more
      BySequence _ -> False

-- | Whether this, which has scrolled away, is more than the next echo, with
-- some room for a prompt's text. An echo has no more line breaks than that
-- either, so blank lines without end are none (regression 188).
--
-- >>> let e = expecting (ByText False) [Expected "f x" "f x"]
-- >>> map (`outgrownBy` e) ["f", T.replicate 100 "1", T.replicate 100 "\n"]
-- [False,True,True]
outgrownBy :: Text -> Echoes -> Bool
outgrownBy t e = T.length (visible t) > most || T.count "\n" t > most
  where
    most = 64 + maybe 0 (T.length . (.shows)) (viaNonEmpty head e.lines)
