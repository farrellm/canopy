{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE StrictData #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE UndecidableInstances #-}

-- | The application's state (DESIGN.md §6.4): plain values, no handle and no
-- region-tagged value (D25), so 'Canopy.App.Update.update' is a pure
-- function that a test drives with no terminal (§11.4). Strict (§10.7).
module Canopy.App.Model
  ( -- * The model
    Model (..),
    Settings (..),
    initialModel,
    liveChild,

    -- * The host's size
    defaultSize,
    sizeOr,

    -- * The child's lifecycle
    ChildState (..),
    StartupProgress (..),
    PromptInfo (..),
    Submission (..),
    Progress (..),
    PromptEnd (..),
    Queued (..),
    InputFocus (..),
    Echo (..),
    ExitStatus (..),
  )
where

import Canopy.App.Command (Command (..))
import Canopy.Child.Model (ChildId, Launch, SpawnError, Termios)
import Canopy.Profile (Profile)
import Canopy.Session.Block (BlockId)
import Canopy.Session.Frame (Scan, scanStart)
import Canopy.Session.Store (Store)
import Canopy.Session.Store qualified as Store
import Optics (makeFieldLabelsNoPrefix)
import System.Posix.Process (ProcessStatus)
import Tendril.Editor (EditorState, Plugins)
import Tendril.Editor qualified as Editor
import Tendril.Editor.View (Theme)
import Tendril.Keymap.Emacs (emacs)
import Tendril.Term.Input (Size (..))
import Tendril.Text.Width (WidthMode)

-- | What the session was started with, which does not change.
data Settings = Settings
  { -- | how to drive the child
    profile :: Profile,
    -- | the child to run
    launch :: Launch,
    -- | the editor's fast plug-ins
    plugins :: Plugins,
    -- | how the live region looks
    theme :: Theme,
    -- | how the host measures text (§5.7)
    widthMode :: WidthMode
  }

-- | Where the child is in its starting (§7.2). Until M3.9 there is no
-- setup to run: a started child is waiting for its first prompt.
data StartupProgress
  = -- | asked to start, not yet started
    Spawning
  | -- | started, its first prompt not yet seen
    Started ChildId
  deriving stock (Eq, Show)

-- | The child at a prompt.
newtype PromptInfo = PromptInfo
  { -- | the child
    childId :: ChildId
  }
  deriving stock (Eq, Show)

-- | How far the child has said it is with a submission, by its marks (§7.3).
data Progress
  = -- | nothing yet
    Sent
  | -- | it runs: the child marked its output's start (@C@)
    Running
  | -- | it finished: the child marked its end (@D@), and its block has ended
    Finished
  deriving stock (Eq, Show)

-- | An input sent to the child, which it is running.
data Submission = Submission
  { -- | the child
    childId :: ChildId,
    -- | the block it opened, which holds the input
    block :: BlockId,
    -- | how far the child is with it
    progress :: Progress,
    -- | the lines sent that no continuation prompt has followed yet. The
    -- child asks for more only at the prompt after the last
    unread :: Word,
    -- | whether a primary prompt ends it wherever it is drawn, even from a
    -- child that marks its output and has not marked this one's: it was blank
    -- or interrupted, for which a shell may send neither @C@ nor @D@
    anyPrompt :: Bool,
    -- | whether a queued C-d went out after it, at its continuation prompt.
    -- The child's next prompt of either kind answers that, wherever it is
    -- drawn, and what is queued behind the C-d waits for it
    endSent :: Bool
  }
  deriving stock (Eq, Show)

makeFieldLabelsNoPrefix ''Submission

-- | What is known of whether the child marks a primary prompt's end (@B@),
-- which not every shell integration does (§7.3).
data PromptEnd
  = -- | no prompt of its has ended yet
    NotKnown
  | -- | it has marked one
    Marked
  | -- | it went on from a prompt with none marked, and has marked none since
    Omitted
  deriving stock (Eq, Show)

-- | What waits for the child's next prompt.
data Queued
  = -- | an input
    QueuedInput Text
  | -- | C-d, pressed after inputs that still wait: the child's end-of-file
    -- character, which must not reach it before them
    QueuedEnd
  deriving stock (Eq, Show)

-- | Whether a busy child's input is shown (§6.4).
data Echo
  = -- | as typed
    Visible
  | -- | masked: the child cleared @ECHO@, a password prompt
    Masked
  deriving stock (Eq, Show)

-- | Where what is typed while the child is busy goes (§6.4, D26). Until
-- M3.7's quiet timer it is always 'TypeAhead'.
data InputFocus
  = -- | the next submission: queued, sent at the prompt
    TypeAhead
  | -- | the running program's input: each line goes to its terminal at once
    ToProgram Echo
  deriving stock (Eq, Show)

-- | How the child ended.
data ExitStatus
  = -- | it never started
    NeverStarted SpawnError
  | -- | it exited with this status, or one lost to another @waitpid@
    ExitedWith (Maybe ProcessStatus)
  deriving stock (Eq, Show)

-- | The child's lifecycle (§6.4). Each state carries what it needs, so the
-- child of a state that has one is a field of it, never a 'Maybe' on the
-- model. 'Querying' (M5.5) and 'Paging' (M3.12) come with their steps.
data ChildState
  = -- | starting; submissions are queued
    Starting StartupProgress
  | -- | at a prompt; a submission goes straight out
    Ready PromptInfo
  | -- | running a submission
    Busy Submission InputFocus
  | -- | at a continuation prompt: the submission is unfinished, and the next
    -- input goes straight out as more of it
    Continuing Submission
  | -- | gone
    Exited ExitStatus
  deriving stock (Eq, Show)

-- | The whole state.
data Model = Model
  { settings :: Settings,
    -- | the child
    child :: ChildState,
    -- | its terminal's settings, once it has reported them
    termios :: Maybe Termios,
    -- | whether the child has ever marked its output's start or end (@C@,
    -- @D@), so that a prompt without either, no lower than the last, is one
    -- it drew again (§7.3)
    marksOutput :: Bool,
    -- | whether the child is drawing a primary prompt: it has marked its
    -- start (@A@) and not its end (@B@). A shell may mark the start again,
    -- and the later lines as it does a continuation prompt (§7.3)
    drawing :: Bool,
    -- | whether the child marks a primary prompt's end (@B@). If it does, a
    -- start before the end is the same prompt's on any row; if it does not,
    -- 'drawing' does not say that a continuation prompt is part of the
    -- primary one (§7.3)
    promptEnd :: PromptEnd,
    -- | at a primary prompt, the lines sent that the child had still to read
    -- when it came: only one of them can be continued there, or run with no
    -- mark of its own
    unreadAtPrompt :: Word,
    -- | where the child's output so far leaves the search for marks
    scan :: Scan,
    -- | output the child wrote after the slice its terminal was last fed
    -- (§7.3); fed, a slice at a time, before the loop reads its next event
    unfed :: ByteString,
    -- | the session's blocks
    store :: Store,
    -- | the line editor (§5.8). The application binds none of its own
    -- commands yet.
    editor :: EditorState Void,
    -- | submissions made while the child was not at a prompt, oldest first,
    -- each sent at a prompt (§6.4)
    queued :: Seq Queued,
    -- | the host's size
    hostSize :: Size,
    -- | whether the session is over: the loop stops after this burst
    done :: Bool
  }

makeFieldLabelsNoPrefix ''Model

-- | The model at the start, with the Emacs keymap, and the command that
-- starts the child at the host's size.
initialModel :: Settings -> Size -> (Model, [Command])
initialModel s sz =
  ( Model
      { settings = s,
        child = Starting Spawning,
        termios = Nothing,
        marksOutput = False,
        drawing = False,
        promptEnd = NotKnown,
        unreadAtPrompt = 0,
        scan = scanStart,
        unfed = "",
        store = Store.noBlocks,
        editor = Editor.editor emacs,
        queued = mempty,
        hostSize = sz,
        done = False
      },
    [SpawnChild s.launch sz]
  )

-- | The size of a host that has never said its own: 80 by 24.
defaultSize :: Size
defaultSize = Size 80 24 0 0

-- | The size the host told, after this one. A width or height of 0 is one
-- the host does not say, and keeps the one before.
sizeOr :: Size -> Size -> Size
sizeOr before told = told {columns = known before.columns told.columns, rows = known before.rows told.rows}
  where
    known old new = if new == 0 then old else new

-- | The child, while there is one running.
liveChild :: ChildState -> Maybe ChildId
liveChild = \case
  Starting Spawning -> Nothing
  Starting (Started c) -> Just c
  Ready p -> Just p.childId
  Busy sub _ -> Just sub.childId
  Continuing sub -> Just sub.childId
  Exited _ -> Nothing
