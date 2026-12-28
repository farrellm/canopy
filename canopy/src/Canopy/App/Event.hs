-- | What the event loop is told (DESIGN.md §1.4, §6.4): each feeder's
-- input, and what an interpreted 'Canopy.App.Command.Command' reports. A
-- closed sum, which 'Canopy.App.Update.update' handles totally (§10.4).
module Canopy.App.Event
  ( Event (..),
    Place (..),
  )
where

import Canopy.Child.Model (ChildEvent, ChildId, SpawnError)
import Canopy.Session.Block (BlockId)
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
  | -- | on the alternate screen, where there is no watermark to compare with,
    -- or not looked up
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
  | -- | The output captured for a block, as VT, and as plain text if
    -- 'Canopy.App.Command.CaptureOutput' asked for it (§7.3).
    Captured BlockId ByteString (Maybe Text)
  | -- | An answer to one of the editor's requests (§5.5).
    EditorAnswer Answer
  deriving stock (Eq, Show)
