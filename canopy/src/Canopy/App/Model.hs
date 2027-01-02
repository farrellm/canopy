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
    inputFocus,
    beforeOutput,
    awaitsEcho,
    hidesEcho,
    AppCommand (..),

    -- * The child's lifecycle
    ChildState (..),
    StartupProgress (..),
    PromptInfo (..),
    Submission (..),
    Progress (..),
    EndedBy (..),
    Queued (..),
    InputFocus (..),
    Typing (..),
    guessing,
    Echo (..),
    Chosen (..),
    ExitStatus (..),
  )
where

import Canopy.App.Command (Command (SpawnChild))
import Canopy.Child.Model (ChildId, Launch, SpawnError, Termios)
import Canopy.Profile (Profile, Setup)
import Canopy.Session.Block (BlockId, Piece)
import Canopy.Session.Echo (Echoes, awaited, noEchoes, overdue)
import Canopy.Session.Frame (Marks, Scan, drawingPrompt, noMarks, scanStart)
import Canopy.Session.Store (Store)
import Canopy.Session.Store qualified as Store
import Optics (makeFieldLabelsNoPrefix)
import System.Posix.Process (ProcessStatus)
import Tendril.Edit.Command qualified as Edit (Command (App), EditState)
import Tendril.Editor (EditorState, Plugins)
import Tendril.Editor qualified as Editor
import Tendril.Editor.View (Theme)
import Tendril.Keymap (Key (..), bind, key, withCtrl)
import Tendril.Keymap.Emacs (emacs)
import Tendril.Render.Doc (Doc)
import Tendril.Term.Input (Size)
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

-- | The child at a prompt.
data PromptInfo = PromptInfo
  { -- | the child
    childId :: ChildId,
    -- | the lines sent that the child had still to read when the prompt came:
    -- only one of them can be continued there, or run with no mark of its own
    unreadAtPrompt :: Word,
    -- | output that has scrolled away since, while there are
    -- such lines: it is the next one's, if that turns out to have run
    scrolledSince :: Seq Piece,
    -- | the last of that, not yet printed, since it may be the echo of the next
    -- one (§7.4)
    unshownSince :: Seq Piece,
    -- | whether the child has been quiet at this prompt. Until it has, while
    -- there are such lines, it is taken to be reading them, and what is
    -- submitted waits for the prompt after them
    settled :: Bool
  }
  deriving stock (Eq, Show)

makeFieldLabelsNoPrefix ''PromptInfo

-- | How far the child has said it is with a submission, by its marks (§7.3).
data Progress
  = -- | nothing yet
    Sent
  | -- | the child has echoed the input, so it is reading it no more. What it
    -- writes now is output (§7.4), or it marks where that starts
    Echoed
  | -- | it runs: the child marked its output's start (@C@)
    Running
  | -- | it finished: the child marked its end (@D@), and its block has ended
    Finished
  deriving stock (Eq, Show)

-- | Which prompt ends a submission that the child has marked no output of,
-- from a child that marks its output. A prompt known to be a new one always
-- does (§7.3).
data EndedBy
  = -- | only a new one
    NewPrompt
  | -- | a primary one, wherever it is drawn: the input was blank or
    -- interrupted, for which a shell may send neither @C@ nor @D@
    AnyPrimary
  | -- | one of either kind, wherever it is drawn: a queued C-d went out after
    -- the input, at its continuation prompt. The child's next prompt answers
    -- that, and what is queued behind the C-d waits for it
    AnyPrompt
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
    -- | the lines of earlier inputs that the child had still to read when it
    -- was sent. They are apart from its own, which alone say whether a
    -- continuation prompt asks for more: a program may have read these itself
    ahead :: Word,
    -- | whether a prompt has started since on a lower row, from a child not
    -- known to mark a prompt's end. It is one more start of the prompt that the
    -- submission was sent at if an end or output is marked next, and a new one
    -- if the child goes quiet
    promptSeen :: Bool,
    -- | whether a prompt has started since on the row it was sent at, before
    -- its echo. It was drawn again if the echo comes, and is a new one if the
    -- child goes quiet
    redrawn :: Bool,
    -- | which prompt ends it with no other mark
    endedBy :: EndedBy,
    -- | output of its that scrolled away and is not yet printed, since it may
    -- be the echo of the input: the child marks its output's start, and has
    -- not yet
    unshown :: Seq Piece,
    -- | where the user said that typed input goes while it runs, if they did
    chosen :: Maybe Chosen
  }
  deriving stock (Eq, Show)

-- | Where the user said that typed input goes (§6.4), in place of the guess.
data Chosen
  = -- | to the running program
    ToRunning
  | -- | to the queue; and whether that was said while the child's echo was off,
    -- since a child that turns it off later is asking for a password, which
    -- must not be queued as an input
    ToQueue Bool
  deriving stock (Eq, Show)

makeFieldLabelsNoPrefix ''Submission

-- | What waits for the child's next prompt.
data Queued
  = -- | an input, and how it is drawn, which it is printed as once it is
    -- sent, below the output of what runs before it
    QueuedInput Text Doc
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

-- | Where what is typed while the child is busy goes (§6.4, D26).
data InputFocus
  = -- | the next submission: queued, sent at the prompt
    TypeAhead
  | -- | the running program's input: each line goes to its terminal at once
    ToProgram Echo
  deriving stock (Eq, Show)

-- | Where what is typed goes while the child runs something that is no
-- submission: as it starts, and as it exits (§6.4).
data Typing = Typing
  { -- | where
    focus :: InputFocus,
    -- | where the user said, if they did
    chosen :: Maybe Chosen
  }
  deriving stock (Eq, Show)

makeFieldLabelsNoPrefix ''Typing

-- | Until the child is looked at, and with nothing said by the user.
guessing :: Typing
guessing = Typing {focus = TypeAhead, chosen = Nothing}

-- | Where the child is in its starting (§7.2).
data StartupProgress
  = -- | asked to start, not yet started
    Spawning
  | -- | started, with no setup to do or none that worked: waiting for its
    -- first marked prompt
    Started ChildId Typing
  | -- | started, and to be set up once its own line editor has the terminal and
    -- it is quiet; and whether it has been, since it last wrote
    AwaitingEditor ChildId Setup Bool Typing
  | -- | its setup is typed: waiting for the first marked prompt, with what has
    -- scrolled away of its output since, which is shown if none comes
    SettingUp ChildId (Seq Piece)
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
  | -- | its side channel is closed, so it reads no more inputs, and it is to
    -- exit. What it runs at its end may read its terminal
    Exiting ChildId Typing
  | -- | gone
    Exited ExitStatus
  deriving stock (Eq, Show)

-- | What the application binds keys to, beside the editor's commands.
data AppCommand
  = -- | send what is typed while the child is busy to the running program, or
    -- queue it, whichever it does not do now (§6.4)
    ToggleFocus
  deriving stock (Eq, Show)

-- | The whole state.
data Model = Model
  { settings :: Settings,
    -- | the child
    child :: ChildState,
    -- | its terminal's settings, once it has reported them
    termios :: Maybe Termios,
    -- | what its marks have said of how it draws its prompts (§7.3)
    marks :: Marks,
    -- | where the child's output so far leaves the search for marks
    scan :: Scan,
    -- | the echoes that are to come of what it was sent (§7.4)
    expected :: Echoes,
    -- | whether the slice its terminal was last fed ends where an echo may
    echoStop :: Bool,
    -- | whether the user was told that the child does not read cooked lines, as
    -- its profile says it does
    rawNoticed :: Bool,
    -- | output the child wrote after the slice its terminal was last fed
    -- (§7.3); fed, a slice at a time, before the loop reads its next event
    unfed :: ByteString,
    -- | how many times the child has begun or ended a synchronized-output
    -- hold, so that a hold's number is this only while it is on
    holds :: Word,
    -- | the number of the quiet timer last set, the only one that counts
    quiets :: Word,
    -- | whether the child's line editor takes a bracketed paste (mode 2004)
    pastes :: Bool,
    -- | the session's blocks
    store :: Store,
    -- | the line editor (§5.8)
    editor :: EditorState AppCommand,
    -- | once something was typed in the editor while it was masked, and is
    -- never to be shown: what the editor held before that, whose kill ring and
    -- registers have none of it
    secret :: Maybe Edit.EditState,
    -- | submissions made while the child was not at a prompt, oldest first,
    -- each sent at a prompt (§6.4)
    queued :: Seq Queued,
    -- | the host's size
    hostSize :: Size,
    -- | whether the session is over: the loop stops after this burst
    done :: Bool
  }

makeFieldLabelsNoPrefix ''Model

-- | The model at the start, with the Emacs keymap and C-x o, on which Emacs
-- goes to its other window, for 'ToggleFocus'; and the command that
-- starts the child at the host's size.
initialModel :: Settings -> Size -> (Model, [Command])
initialModel s sz =
  ( Model
      { settings = s,
        child = Starting Spawning,
        termios = Nothing,
        marks = noMarks,
        scan = scanStart,
        expected = noEchoes,
        echoStop = False,
        rawNoticed = False,
        unfed = "",
        holds = 0,
        quiets = 0,
        pastes = False,
        store = Store.noBlocks,
        editor = Editor.editor (bind (withCtrl (key (Char 'x')) :| [key (Char 'o')]) (Edit.App ToggleFocus) emacs),
        secret = Nothing,
        queued = mempty,
        hostSize = sz,
        done = False
      },
    [SpawnChild s.launch sz]
  )

-- | The child, while there is one running.
liveChild :: ChildState -> Maybe ChildId
liveChild = \case
  Starting Spawning -> Nothing
  Starting (Started c _) -> Just c
  Starting (AwaitingEditor c _ _ _) -> Just c
  Starting (SettingUp c _) -> Just c
  Ready p -> Just p.childId
  Busy sub _ -> Just sub.childId
  Continuing sub -> Just sub.childId
  Exiting c _ -> Just c
  Exited _ -> Nothing

-- | Where what is typed goes: to the running program only while one runs, or
-- while the child starts or exits.
inputFocus :: ChildState -> InputFocus
inputFocus = \case
  Busy _ focus -> focus
  Starting Spawning -> TypeAhead
  Starting (Started _ t) -> t.focus
  Starting (AwaitingEditor _ _ _ t) -> t.focus
  Starting (SettingUp _ _) -> TypeAhead
  Ready _ -> TypeAhead
  Continuing _ -> TypeAhead
  Exiting _ t -> t.focus
  Exited _ -> TypeAhead

-- | Whether the child has not said that the submission runs, or ran.
beforeOutput :: Submission -> Bool
beforeOutput sub = case sub.progress of
  Sent -> True
  Echoed -> True
  Running -> False
  Finished -> False

-- | Whether what the child writes now may be its echo of a line that it was
-- sent: it was sent one and has not said that it runs, or is at a prompt with
-- some left to read. While it draws its prompt it is not: the line discipline
-- may echo there what a line editor is about to echo again (regression 125),
-- and from a child that marks no prompt's end, the prompt's text comes first.
awaitsEcho :: Model -> Bool
awaitsEcho m = awaited m.expected && not (drawingPrompt m.marks) && reading
  where
    reading = case m.child of
      Busy sub _ -> beforeOutput sub
      Continuing sub -> sub.unread > 0
      Ready p -> p.unreadAtPrompt > 0
      Starting _ -> False
      Exiting _ _ -> False
      Exited _ -> False

-- | Whether what the child has written is kept from view as what may be an
-- echo. Not once the child has gone quiet, though one may still come: it may
-- be a question.
hidesEcho :: Model -> Bool
hidesEcho m = awaitsEcho m && not quiet
  where
    quiet = case m.child of
      Ready p -> p.settled
      Busy _ _ -> overdue m.expected
      Continuing _ -> overdue m.expected
      Starting _ -> False
      Exiting _ _ -> False
      Exited _ -> False
