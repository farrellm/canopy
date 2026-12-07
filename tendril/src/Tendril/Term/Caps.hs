{-# LANGUAGE StrictData #-}

-- | What the host terminal can do, as it answers (DESIGN.md §5.7): the
-- queries tendril sends at startup, what their replies say, and the modes
-- it turns on from them. Pure: "Tendril.Term.Tty"'s @probe@ sends the
-- queries and reads the replies.
--
-- __DA1 is the sentinel.__ Every terminal answers DA1 (@CSI c@), and a
-- terminal answers in order, so 'queries' asks it last: when its reply
-- comes, every other query has been answered or never will be ('complete').
-- A host that answers nothing is waited for only until the caller's
-- timeout, and is then taken to have none of what was asked.
--
-- __What is asked__: the kitty keyboard protocol's flags (@CSI ? u@), and
-- DECRQM for synchronized output (2026), grapheme-cluster mode (2027),
-- in-band resize reports (2048) and bracketed paste (2004). From the
-- replies, tendril takes the kitty protocol where the host has it
-- ('kittyKeyboard'), sends frames in synchronized output where it has that
-- ('sync'), measures text by clusters where mode 2027 is set or can be
-- ('widthMode'), and has the host report its size in its input where it can
-- ('inBandResize'), in order with the keys, rather than by @SIGWINCH@
-- alone. 'modes' gives the bytes that turn those on, and the bytes that put
-- them back.
module Tendril.Term.Caps
  ( -- * Probing
    Caps (..),
    unknown,
    queries,
    heard,
    complete,

    -- * What the host has
    kittyKeyboard,
    keyboardFlags,
    sync,
    widthMode,
    inBandResize,

    -- * Modes
    Modes (..),
    modes,
  )
where

import Data.ByteString.Char8 qualified as BC
import Data.Map.Strict qualified as Map
import Tendril.Term.Input (ModeFamily (..), ModeSetting (..), TerminalReply (..))
import Tendril.Term.Output (Sync (..))
import Tendril.Text.Width (WidthMode (..))

-- $setup
-- >>> import Tendril.Term.Input (ModeFamily (..), ModeSetting (..), TerminalReply (..))

-- | What the host has said so far, in reply to 'queries'.
data Caps = Caps
  { -- | its DA1 reply, the sentinel: once this has come, nothing more will
    primary :: Maybe [Int],
    -- | the kitty keyboard protocol's flags, if it answered their query
    kittyFlags :: Maybe Int,
    -- | each DEC private mode it reported, by number
    decModes :: Map Int ModeSetting
  }
  deriving stock (Eq, Show)

-- | Nothing heard: a host with none of what is asked.
unknown :: Caps
unknown = Caps {primary = Nothing, kittyFlags = Nothing, decModes = Map.empty}

-- | The queries, in the order sent, DA1 last.
--
-- >>> queries
-- "\ESC[?u\ESC[?2026$p\ESC[?2027$p\ESC[?2048$p\ESC[?2004$p\ESC[c"
queries :: ByteString
queries = "\ESC[?u" <> foldMap decrqm asked <> "\ESC[c"
  where
    decrqm m = dec m <> "$p"

-- | Take in a reply. A reply to none of 'queries' changes nothing, and
-- nothing changes once DA1's reply has come.
heard :: TerminalReply -> Caps -> Caps
heard r c
  | complete c = c
  | otherwise = case r of
      PrimaryAttributes as -> c {primary = Just as}
      KittyKeyboardFlags f -> c {kittyFlags = Just f}
      ModeReport DecMode m s
        | m `elem` asked ->
            c {decModes = Map.insert m s c.decModes}
      _ -> c

-- | Whether DA1's reply has come, so no other reply will.
complete :: Caps -> Bool
complete c = isJust c.primary

-- | Whether the host has the kitty keyboard protocol: it answered the
-- query for its flags.
kittyKeyboard :: Caps -> Bool
kittyKeyboard c = isJust c.kittyFlags

-- | The kitty keyboard protocol's flags tendril pushes: disambiguate escape
-- codes (1), so that Escape and every key with a modifier is a sequence of
-- its own, and report alternate keys (4), so that a shifted character key
-- comes with the character it typed (D36). Releases (2) are not asked for,
-- since the editor ignores them, nor every key as an escape code (8), since
-- plain text is read as typed.
keyboardFlags :: Int
keyboardFlags = 5

-- | Whether frames are sent in synchronized output: the host reported mode
-- 2026 as one it knows and can set.
--
-- >>> sync (heard (ModeReport DecMode 2026 Reset) unknown)
-- Synchronized
-- >>> sync unknown
-- Unsynchronized
sync :: Caps -> Sync
sync c = if has synchronizedOutput c then Synchronized else Unsynchronized

-- | How the host measures text: by clusters where mode 2027 is set, or
-- reset but settable ('modes' sets it), by code points otherwise.
widthMode :: Caps -> WidthMode
widthMode c = if has graphemeClusters c then Clusters else CodePoints

-- | Whether the host reports its size in its input (mode 2048, a
-- 'Tendril.Term.Input.Resize' event), once 'modes' are on: it reported the
-- mode as one it knows and can set.
--
-- >>> inBandResize (heard (ModeReport DecMode 2048 Reset) unknown)
-- True
inBandResize :: Caps -> Bool
inBandResize = has inBandResizeMode

-- | Whether the host reported the mode set, or as one it can set.
has :: Int -> Caps -> Bool
has m c = settable (Map.lookup m c.decModes)

-- | Whether a mode so reported is set, or can be.
settable :: Maybe ModeSetting -> Bool
settable = \case
  Just Set -> True
  Just Reset -> True
  Just PermanentlySet -> True
  Just PermanentlyReset -> False
  Just NotRecognized -> False
  Nothing -> False

-- | The bytes that turn on what tendril uses of the host, and the bytes that
-- put it back. A mode already set is left alone, and so left set.
data Modes = Modes
  { -- | sent once raw mode is entered, and again on each return from a stop
    on :: ByteString,
    -- | sent before raw mode is left, for a stop and for good
    off :: ByteString
  }
  deriving stock (Eq, Show)

-- | Both turned on, the left first, and put back in reverse order.
instance Semigroup Modes where
  a <> b = Modes {on = a.on <> b.on, off = b.off <> a.off}

-- | Nothing turned on.
instance Monoid Modes where
  mempty = Modes {on = "", off = ""}

-- | What to turn on for these capabilities: the kitty keyboard protocol
-- with 'keyboardFlags', pushed onto its stack and popped off; modes 2027 and
-- 2048 where the host reported them reset; and bracketed paste (2004) unless the
-- host reported it set already or does not know it. A host that does not
-- answer DECRQM has bracketed paste turned on anyway: nearly every terminal
-- has it, and one without ignores the mode.
--
-- >>> modes unknown
-- Modes {on = "\ESC[?2004h", off = "\ESC[?2004l"}
modes :: Caps -> Modes
modes c = kitty <> settableOff graphemeClusters <> settableOff inBandResizeMode <> paste
  where
    kitty
      | kittyKeyboard c = Modes {on = "\ESC[>" <> BC.pack (show keyboardFlags) <> "u", off = "\ESC[<u"}
      | otherwise = mempty
    paste = setReset bracketedPaste $ case Map.lookup bracketedPaste c.decModes of
      Nothing -> True
      Just Reset -> True
      Just _ -> False
    settableOff m = setReset m (Map.lookup m c.decModes == Just Reset)
    setReset m b
      | b = Modes {on = dec m <> "h", off = dec m <> "l"}
      | otherwise = mempty

-- | A DEC private mode's parameter, for a sequence that ends after it.
dec :: Int -> ByteString
dec m = "\ESC[?" <> BC.pack (show m)

-- | Synchronized output.
synchronizedOutput :: Int
synchronizedOutput = 2026

-- | Grapheme-cluster mode.
graphemeClusters :: Int
graphemeClusters = 2027

-- | In-band resize reports.
inBandResizeMode :: Int
inBandResizeMode = 2048

-- | The DEC modes asked about, in the order asked.
asked :: [Int]
asked = [synchronizedOutput, graphemeClusters, inBandResizeMode, bracketedPaste]

-- | Bracketed paste.
bracketedPaste :: Int
bracketedPaste = 2004
