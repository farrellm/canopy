-- | What 'Canopy.App.Update.update' asks of the world (DESIGN.md §1.4):
-- plain values that "Canopy.App.Interpret" carries out, so the core does no
-- IO and holds no handle (§2.6 rule 4, D25). What a command finds out comes
-- back as an 'Canopy.App.Event.Event'.
module Canopy.App.Command
  ( Command (..),
  )
where

import Canopy.Child.Model (ChildId, Launch)
import Canopy.Session.Block (BlockId, Piece)
import Canopy.Session.Frame (Slice)
import Tendril.Editor (HistoryEntry, HistoryQuery, Revision)
import Tendril.Render.Doc (Doc)
import Tendril.Term.Input (Size)
import Tendril.Text.Buffer (Buffer)
import Tendril.Text.Units (Offset, Unit (..))

-- | One thing to do. A list of them is done in order.
data Command
  = -- | Start the child on a terminal of the size, and its own terminal
    -- emulator with it; answered by 'Canopy.App.Event.Spawned'.
    SpawnChild Launch Size
  | -- | Write to the child's terminal, as its keyboard (§6.3).
    SendChild ChildId ByteString
  | -- | Write to the terminal of a child that reads cooked lines, unechoed but
    -- for the lines' ends (§7.4).
    SendUnechoed ChildId ByteString
  | -- | Write a text to the child's terminal as a bracketed paste, and Enter
    -- after it (§7.5).
    PasteToChild ChildId Text
  | -- | Send a text on the child's side channel, as one frame (§7.5).
    SubmitToChild ChildId Text
  | -- | Close the child's side channel after the submissions sent before: the
    -- user has ended its input (§7.5).
    EndSubmissions ChildId
  | -- | Interrupt the child, as Ctrl-C does (§6.2).
    InterruptChild ChildId
  | -- | Resize the child's terminal and its emulator; the emulator's report
    -- comes back as 'Canopy.App.Event.Fed'.
    ResizeChild ChildId Size
  | -- | Feed the child's output to its terminal emulator, which reports
    -- what it found as 'Canopy.App.Event.Fed', after the rows it scrolled
    -- away, if any, as 'Canopy.App.Event.Scrolled'.
    FeedTerminal ChildId Slice
  | -- | Read what is from the watermark to the child's cursor, which may be its
    -- echo of an input; answered by 'Canopy.App.Event.EchoRead'.
    ReadEcho ChildId
  | -- | Put the commit watermark at the child's cursor: output starts there
    -- (§7.3).
    MoveWatermark
  | -- | Put it at the start of the cursor's row: the child ended a line of its
    -- echo, and may still go back to where the next one starts (§7.4).
    MoveWatermarkToRow
  | -- | Capture the rest of the block's output, from the watermark to the
    -- child's cursor, print it above the live region, and put the watermark
    -- at the cursor; answered by 'Canopy.App.Event.Captured'.
    CaptureOutput BlockId
  | -- | Print what is from the watermark to the child's cursor, if it is not
    -- blank, and put the watermark there: output that is no block's, such as
    -- a banner before the first prompt.
    CommitLoose
  | -- | The same, if the child's cursor is on a lower row than the watermark, and
    -- otherwise only put the watermark there: what is on the one row is the
    -- text of a prompt whose end the child does not mark (§7.3).
    CommitBelowPrompt
  | -- | Print what is from the watermark to the end of the row above the child's
    -- cursor, if it is not blank, and put the watermark at the start of the
    -- cursor's row, which has a prompt that is not marked (§7.2).
    CommitAbovePrompt
  | -- | Print captured output above the live region.
    CommitOutput Piece
  | -- | Report 'Canopy.App.Event.HoldExpired' with this number once a
    -- synchronized-output hold that begins now has lasted too long. It
    -- replaces the last one asked for.
    LimitHold Word
  | -- | Set the quiet timer (§6.4): report 'Canopy.App.Event.Quiet' with this
    -- number once nothing has replaced it for as long as a child takes to go
    -- quiet.
    WatchQuiet Word
  | -- | Report 'Canopy.App.Event.SetupOverdue' once the child's setup has
    -- taken this many microseconds (§7.2).
    LimitSetup ChildId Int
  | -- | Read the child's terminal settings now, and where its cursor is;
    -- answered by 'Canopy.App.Event.Looked'.
    LookAt ChildId
  | -- | Note which process group has the child's terminal, at a primary prompt:
    -- its line editor's, which a later 'LookAt' compares with (§6.4).
    NotePrompt ChildId
  | -- | End the child's synchronized-output hold.
    EndHold
  | -- | Print documents above the live region, into the host's scrollback
    -- (§5.6).
    CommitDocs [Doc]
  | -- | Keep an input in the history.
    Remember HistoryEntry
  | -- | Ask the history; answered by 'Canopy.App.Event.EditorAnswer'.
    AskHistory HistoryQuery
  | -- | Ask for completions at a place in a revision's text; answered by
    -- 'Canopy.App.Event.EditorAnswer'.
    AskCompletions Revision Buffer (Offset 'CodePoint)
  | -- | Ask for a hint for a revision's text; answered by
    -- 'Canopy.App.Event.EditorAnswer'.
    AskHint Revision Buffer
  deriving stock (Eq, Show)
