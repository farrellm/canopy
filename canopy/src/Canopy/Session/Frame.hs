{-# LANGUAGE StrictData #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE UndecidableInstances #-}

-- | Cutting the child's output at its OSC 133 marks, and what the marks so far
-- say of how the child draws its prompts (DESIGN.md §7.3).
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
  ( -- * Cutting at marks
    Scan,
    scanStart,
    cut,

    -- * What the marks have said
    Marks,
    noMarks,
    promptStarted,
    promptEnded,
    wentOn,
    outputStarted,
    outputEnded,
    abandoned,
    marksOutput,
    samePrompt,
    withinPrompt,
  )
where

import Data.ByteString qualified as BS
import Optics (makeFieldLabelsNoPrefix, (%~), (.~))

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

-- | What is known of whether the child marks a primary prompt's end (@B@),
-- which not every shell integration does.
data PromptEnd
  = -- | no prompt of its has ended yet
    NotKnown
  | -- | it has marked one
    Marked
  | -- | it went on from a prompt with none marked, and has marked none since
    Omitted
  deriving stock (Eq, Show)

-- | What the child's marks have said so far of which it sends, and of the
-- prompt it is drawing.
data Marks = Marks
  { -- | whether the child has ever marked its output's start or end (@C@,
    -- @D@), so that a prompt without either, no lower than the last, is one
    -- it drew again
    output :: Bool,
    -- | whether the child is drawing a primary prompt: it has marked its
    -- start (@A@) and not its end (@B@). A shell may mark the start again,
    -- and the later lines as it does a continuation prompt
    drawing :: Bool,
    -- | whether the child marks a primary prompt's end (@B@). If it does, a
    -- start before the end is the same prompt's on any row; if it does not,
    -- 'drawing' does not say that a continuation prompt is part of the
    -- primary one
    promptEnd :: PromptEnd
  }
  deriving stock (Eq, Show)

makeFieldLabelsNoPrefix ''Marks

-- | Before the child has marked anything.
noMarks :: Marks
noMarks = Marks {output = False, drawing = False, promptEnd = NotKnown}

-- | A primary prompt's start (@A@).
promptStarted :: Marks -> Marks
promptStarted = #drawing .~ True

-- | A prompt's end (@B@), a primary one's if one was being drawn.
promptEnded :: Marks -> Marks
promptEnded k = k & #promptEnd %~ (if k.drawing then const Marked else id) & #drawing .~ False

-- | The child has gone on from its prompt, which it has drawn by now.
wentOn :: Marks -> Marks
wentOn = (#drawing .~ False) . unended

-- | The output's start (@C@).
outputStarted :: Marks -> Marks
outputStarted = (#output .~ True) . wentOn

-- | The output's end (@D@).
outputEnded :: Marks -> Marks
outputEnded = (#output .~ True) . unended

-- | The prompt being drawn, if any, may never be finished: the next start is a
-- new one's.
abandoned :: Marks -> Marks
abandoned = #drawing .~ False

-- | If the child was still drawing its prompt when it went on, it marks no
-- prompt's end, unless it has marked one before.
unended :: Marks -> Marks
unended k
  | k.drawing && k.promptEnd == NotKnown = k & #promptEnd .~ Omitted
  | otherwise = k

-- | Whether the child has ever marked its output's start or end.
marksOutput :: Marks -> Bool
marksOutput = (.output)

-- | Whether a primary prompt's start is one more of the prompt being drawn,
-- given whether it is known to be no lower than the last mark.
samePrompt :: Bool -> Marks -> Bool
samePrompt notBelow k = k.drawing && (notBelow || k.promptEnd == Marked)

-- | Whether a continuation prompt's start is a later line of the primary
-- prompt being drawn.
withinPrompt :: Marks -> Bool
withinPrompt k = k.drawing && k.promptEnd /= Omitted
