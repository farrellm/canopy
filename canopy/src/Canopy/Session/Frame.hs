{-# LANGUAGE StrictData #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE UndecidableInstances #-}

-- | Cutting the child's output at its OSC 133 marks, and what the marks so far
-- say of how the child draws its prompts (DESIGN.md §7.3).
--
-- A block's content is what the child's terminal shows at the mark that ends
-- it, and the bytes after that mark, which may clear the screen, often come
-- in the same read. So output is fed to the terminal in slices that end where
-- a mark does, and what a mark asks for is done before the next slice. A
-- slice also ends on both sides of what erases the screen, so that what was
-- there is captured and where the output starts again is seen.
--
-- Only 'cut' decides where a slice ends; the terminal parses the marks. A cut
-- anywhere is harmless, since a sequence may be split across feeds (§4.5), so
-- one made at bytes that only look like a mark costs a feed and no more.
module Canopy.Session.Frame
  ( -- * Cutting
    Scan,
    scanStart,
    Slice (..),
    Erased (..),
    sliceLimit,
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
    maybeSamePrompt,
    endOmitted,
    withinPrompt,
    drawingPrompt,
    awaitingPromptEnd,
    omitsPromptEnd,
  )
where

import Data.Bits (shiftL, (.|.))
import Data.ByteString qualified as BS
import Optics (makeFieldLabelsNoPrefix, (%~), (.~))

-- | Where the output so far leaves the search, since a read may end inside a
-- sequence.
data Scan
  = -- | in no sequence it knows
    Ground
  | -- | after an ESC
    Escaped
  | -- | in a CSI sequence, with this many bytes of parameters so far, packed
    -- as 'packed' does. Output in colour has many, and a string would be
    -- copied for each byte
    Control Int Word64
  | -- | this many bytes into a mark's introducer
    Introducer Int
  | -- | the introducer, and not yet the mark's end
    InMark
  deriving stock (Eq, Show)

-- | At the start of the child's output.
scanStart :: Scan
scanStart = Ground

-- | What the child erased, where that moves the start of what it is writing
-- (§7.3).
data Erased
  = -- | the whole screen: @ED 2@, @DECSED 2@, or a full reset
    Screenful
  | -- | from the cursor to the screen's end: @ED 0@, or @DECSED 0@
    BelowCursor
  deriving stock (Eq, Show)

-- | A slice of output, to be fed to the child's terminal before the next.
data Slice = Slice
  { -- | its bytes
    bytes :: ByteString,
    -- | what its end erased, if it did: the slice is then that sequence, or
    -- the last of it
    erased :: Maybe Erased
  }
  deriving stock (Eq, Show)

-- | The most bytes in a slice. A slice of so many scrolls at most as many
-- rows, so what it scrolls away can be captured after it, if the child's
-- scrollback holds more (§12.2).
sliceLimit :: Int
sliceLimit = 16384

-- | What a mark starts with.
introducer :: ByteString
introducer = "\ESC]133;"

-- | The next slice, what is left, and the scan to go on with. A slice ends
-- after the first of:
--
-- * an OSC 133 mark;
-- * a sequence that erases the screen, or the scrollback (@ED@, or @DECSED@,
--   which spares protected cells: regression 153), or resets the terminal,
--   which is also a slice of its own, so that what it erases is captured
--   before it;
-- * the start of synchronized output, whose frame is what is on the screen
--   there;
-- * 'sliceLimit' bytes.
--
-- >>> let (a, b, _) = cut scanStart "1\r\n\ESC]133;D;0\a\ESC[2J" in (a, b)
-- (Slice {bytes = "1\r\n\ESC]133;D;0\a", erased = Nothing},"\ESC[2J")
-- >>> let (a, b, _) = cut scanStart "1\r\n\ESC[2J2" in (a, b)
-- (Slice {bytes = "1\r\n", erased = Nothing},"\ESC[2J2")
-- >>> let (a, b, _) = cut scanStart "\ESC[2J2" in (a, b)
-- (Slice {bytes = "\ESC[2J", erased = Just Screenful},"2")
cut :: Scan -> ByteString -> (Slice, ByteString, Scan)
cut s0 whole = go s0 0
  where
    bs = BS.take sliceLimit whole
    -- Nothing in it to stop at.
    out s = (Slice bs Nothing, BS.drop (BS.length bs) whole, s)
    -- The sequence that ends before this byte ends the slice.
    after end er s = let (now, rest) = BS.splitAt end whole in (Slice now er, rest, s)
    -- It is of these bytes, unless a read before had its start. What comes
    -- before it is a slice first.
    alone len end er
      | end > len = let (now, rest) = BS.splitAt (end - len) whole in (Slice now Nothing, rest, Ground)
      | otherwise = after end er Ground
    go s i = case s of
      Ground -> case BS.elemIndex esc (BS.drop i bs) of
        Nothing -> out Ground
        Just n -> go Escaped (i + n + 1)
      Escaped -> next i s $ \case
        0x5B -> go (Control 0 0) (i + 1)
        0x5D -> go (Introducer 2) (i + 1)
        0x63 -> alone 2 (i + 1) (Just Screenful)
        b -> other b i
      Control len ps -> next i s $ \case
        0x4A
          | ps `elem` [packed "", packed "0", packed "?", packed "?0"] -> clears len i (Just BelowCursor)
          | ps `elem` [packed "2", packed "?2"] -> clears len i (Just Screenful)
          -- Of the scrollback alone, which the watermark is not in once what
          -- came before is captured.
          | ps `elem` [packed "3", packed "?3"] -> clears len i Nothing
        0x68 | ps == packed "?2026" -> after (i + 1) Nothing Ground
        b
          | b >= 0x30 && b < 0x40 && len < 5 -> go (Control (len + 1) (pack ps b)) (i + 1)
          | otherwise -> other b i
      -- The terminal ends the sequence, and reports the mark, at the first
      -- of these. For ST that is its ESC, which may start the next mark too.
      InMark -> case BS.findIndex (`BS.elem` "\a\ESC\CAN\SUB") (BS.drop i bs) of
        Nothing -> out InMark
        Just n -> let end = i + n + 1 in after end Nothing (if BS.isSuffixOf "\ESC" (BS.take end bs) then Escaped else Ground)
      Introducer n
        | n == BS.length introducer -> go InMark i
        | otherwise -> next i s $ \b ->
            if Just b == BS.indexMaybe introducer n then go (Introducer (n + 1)) (i + 1) else other b i
    next i s f = maybe (out s) f (BS.indexMaybe bs i)
    -- Not a sequence to stop at, but this byte may start one.
    other b i = go (if b == esc then Escaped else Ground) (i + 1)
    clears len i = alone (3 + len) (i + 1)
    esc = 0x1B

-- | A CSI sequence's parameters, of at most eight bytes, as one number. None
-- of them is a zero byte, so no two are the same number.
packed :: ByteString -> Word64
packed = BS.foldl' pack 0

-- | One byte more.
pack :: Word64 -> Word8 -> Word64
pack ps b = (ps `shiftL` 8) .|. fromIntegral b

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

-- | Whether a primary prompt's start, on a lower row than the last, may be one
-- more of the prompt being drawn all the same: an input's echo came between
-- them, and no prompt has yet shown whether the child marks its end
-- (regression 159).
maybeSamePrompt :: Marks -> Bool
maybeSamePrompt k = k.drawing && k.promptEnd == NotKnown

-- | The child has drawn a prompt and marked no end of it.
endOmitted :: Marks -> Marks
endOmitted = unended

-- | Whether a continuation prompt's start is a later line of the primary
-- prompt being drawn.
withinPrompt :: Marks -> Bool
withinPrompt k = k.drawing && k.promptEnd /= Omitted

-- | Whether the child is drawing a primary prompt, as far as its marks say:
-- what it writes is then the prompt's text. From a child that marks no
-- prompt's end, that is until it goes on from it.
drawingPrompt :: Marks -> Bool
drawingPrompt = (.drawing)

-- | Whether what the child writes after it was sent an input may still be its
-- prompt's text, with a mark to come that says so. An input that was queued is
-- sent at the prompt's start, and a child that marks neither a prompt's end nor
-- its output never says when it goes on from it (regression 151).
awaitingPromptEnd :: Marks -> Bool
awaitingPromptEnd k = k.drawing && (k.output || k.promptEnd /= Omitted)

-- | Whether the child is known to mark no prompt's end, so that 'drawingPrompt'
-- holds for as long as it is at its prompt, whatever else is written there
-- (regression 152).
omitsPromptEnd :: Marks -> Bool
omitsPromptEnd k = k.promptEnd == Omitted
