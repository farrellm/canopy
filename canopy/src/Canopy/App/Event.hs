-- | What the event loop is told (DESIGN.md §1.4, §6.4): each feeder's
-- input, and what an interpreted 'Canopy.App.Command.Command' reports. A
-- closed sum, which 'Canopy.App.Update.update' handles totally (§10.4).
module Canopy.App.Event
  ( Event (..),
    Place (..),
    joinOutput,
  )
where

import Canopy.Child.Model (ChildEvent (..), ChildId, SpawnError, Termios)
import Canopy.Session.Block (BlockId, Piece)
import Data.ByteString qualified as BS
import Ghostty.Effectful.Event (TerminalEvent)
import Tendril.Editor (Answer, Time)
import Tendril.Term.Input (InputEvent, Size)

-- | Where the child's cursor is, against the commit watermark (§7.3). The
-- terminal's own marks cannot say: their rows are the active area's, which
-- scrolls.
data Place
  = -- | on a row below the watermark's, or the watermark's row is gone
    Below
  | -- | on the watermark's row or above it
    NotBelow
  | -- | its row says nothing: on the alternate screen, where there is no
    -- watermark to compare with; after the program erased the watermark's row
    -- and those above it; or not looked up
    Unplaced
  deriving stock (Eq, Show)

-- | One thing that happened, in the order it happened.
data Event
  = -- | What the host sent, stamped with when its feeder read it, for the
    -- editor's undo coalescing (§5.8).
    HostInput Time InputEvent
  | -- | The host's size, after @SIGWINCH@ or its own report.
    HostResized Size
  | -- | The host terminal is gone: the session ends.
    HostGone
  | -- | The child asked for ('Canopy.App.Command.SpawnChild') started, or
    -- could not.
    Spawned (Either SpawnError ChildId)
  | -- | What a child did (§6.3).
    FromChild ChildEvent
  | -- | What the child's terminal reported as it took the child's output
    -- or a resize (§4.5): replies to the child's queries, prompt marks and
    -- the rest, in order; and where that left the child's cursor, which is
    -- looked up only if there is a prompt mark, and is otherwise 'Unplaced'.
    Fed ChildId Place [TerminalEvent]
  | -- | What the child's terminal shows from the watermark to the cursor
    -- ('Canopy.App.Command.ReadEcho'); 'Nothing' on the alternate
    -- screen.
    EchoRead ChildId (Maybe Piece)
  | -- | Whether the child's line editor takes a bracketed paste (mode 2004),
    -- which has changed with the output whose 'Fed' comes next (§7.5).
    PasteMode ChildId Bool
  | -- | Rows from the watermark down that scrolled out of the child's active
    -- area as it took output or a resize, captured, since nothing can change
    -- them now (§7.3). It comes before that output's 'Fed'.
    Scrolled ChildId Piece
  | -- | The rest of a block's output, captured at its end; 'Nothing' if there
    -- was no more (§7.3).
    Captured BlockId (Maybe Piece)
  | -- | The child has held synchronized output for as long as it may, since
    -- the hold of this number began ('Canopy.App.Command.LimitHold').
    HoldExpired Word
  | -- | The child has written nothing for a while since the quiet timer was
    -- last set, with this number ('Canopy.App.Command.WatchQuiet').
    Quiet Word
  | -- | The child has marked no prompt in the time its setup may take
    -- ('Canopy.App.Command.LimitSetup').
    SetupOverdue ChildId
  | -- | How the child is found to be ('Canopy.App.Command.LookAt'): its
    -- terminal's settings, if they could be read, and whether its cursor is
    -- past the start of a row, and whether another process group has the
    -- terminal than at the last prompt an input was sent at.
    Looked ChildId (Maybe Termios) Bool Bool
  | -- | An answer to one of the editor's requests (§5.5).
    EditorAnswer Answer
  deriving stock (Eq, Show)

-- | A burst with each run of one child's output as one event. A child's
-- terminal gives at most 4 KiB a read, and what each event costs beside its
-- bytes would be most of what output without end costs (§12.2).
joinOutput :: [Event] -> [Event]
joinOutput = \case
  FromChild (Output c a) : rest
    | (more@(_ : _), rest') <- run c rest -> FromChild (Output c (BS.concat (a : more))) : joinOutput rest'
  ev : rest -> ev : joinOutput rest
  [] -> []
  where
    run c = \case
      FromChild (Output c' b) : rest | c' == c -> first (b :) (run c rest)
      rest -> ([], rest)
