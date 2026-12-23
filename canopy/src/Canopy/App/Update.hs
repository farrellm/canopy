-- | The state machine (DESIGN.md §1.4, §6.4): one pure function from an
-- event and the model to the next model and what to do. It drives the line
-- editor's 'step' (§5.8), turning each of its requests into a 'Command',
-- and the child's lifecycle from its events and its terminal's.
--
-- 'Event' and 'Command' are closed sums handled totally, and this module
-- has no wildcard alternative (§10.4, @lint/check-wildcards.py@): a new
-- constructor is a compile error here until it is handled.
module Canopy.App.Update
  ( update,
  )
where

import Canopy.App.Command (Command (..))
import Canopy.App.Event (Event (..))
import Canopy.App.Model
import Canopy.Child.Model (ChildEvent (..), ChildFailure (..), ChildId, SpawnError (..), Termios (..))
import Data.Sequence qualified as Seq
import Ghostty.Effectful.Event (PromptKind (..), PromptMark (..), PromptStep (..), TerminalEvent (..))
import Optics ((%~), (.~), (?~))
import Tendril.Editor (Answer (..), EditorInput (..), EditorState, Plugins (..), Request (..), Revision, Time, Validity (..), millis)
import Tendril.Editor qualified as Editor
import Tendril.Editor.View (submitted)
import Tendril.Render.Doc (doc, text)
import Tendril.Term.Input (InputEvent (..), Size)
import Tendril.Text.Buffer (Buffer)

-- | The model after an event, and what it asks to be done, in order.
update :: Event -> Model -> (Model, [Command])
update ev m = case ev of
  HostInput _ (Resize sz) -> hostResized sz m
  HostInput t i -> stepEditor t (Host i) m
  HostResized sz -> hostResized sz m
  HostGone -> (m & #done .~ True, [])
  Spawned (Left e) ->
    ( m & #child .~ Exited (NeverStarted e) & #done .~ True,
      [CommitDocs [doc [text ("canopy: cannot start " <> toText @String e.program <> ": " <> e.reason)]]]
    )
  Spawned (Right c) -> case m.child of
    Starting Spawning -> (m & #child .~ Starting (Started c), [])
    Starting (Started _) -> (m, [])
    Ready _ -> (m, [])
    Busy _ _ -> (m, [])
    Exited _ -> (m, [])
  FromChild ce -> fromChild ce m
  Fed c tevs -> second concat (mapAccumL (flip (terminalEvent c)) m tevs)
  -- The answer's own time is not the editor's concern: only typing and
  -- deleting coalesce, and they are host input.
  EditorAnswer a -> stepEditor (millis 0) (Answer a) m

-- | A new host size, which the child's terminal follows.
hostResized :: Size -> Model -> (Model, [Command])
hostResized told m =
  ( m & #hostSize .~ sz,
    [ResizeChild c sz | sz /= m.hostSize, Just c <- [liveChild m.child]]
  )
  where
    sz = sizeOr m.hostSize told

-- | What a child did. An event of a child that is not the current one is
-- dropped.
fromChild :: ChildEvent -> Model -> (Model, [Command])
fromChild ce m = case ce of
  Output c bs -> ifCurrent c (m, [FeedTerminal c bs])
  TermiosChanged c t -> ifCurrent c (m & #termios ?~ t, [])
  Failed c f -> ifCurrent c (m, [CommitDocs [doc [text ("canopy: " <> failure f)]]])
  Ended c st -> ifCurrent c (m & #child .~ Exited (ExitedWith st) & #done .~ True, [])
  where
    ifCurrent c r = if liveChild m.child == Just c then r else (m, [])
    failure = \case
      NoChannel -> "the child has no side channel"
      WriteFailed e -> "cannot write to the child: " <> e
      ReadFailed e -> "cannot read the child: " <> e

-- | What the child's terminal reported. Replies to the child's queries go
-- back to it; a primary prompt's start puts the child at a prompt, and an
-- output's start makes it busy (§7.3).
-- The rest is for later steps: blocks and their marks (M3.5), the title,
-- the clipboard and the bell (M6).
terminalEvent :: ChildId -> TerminalEvent -> Model -> (Model, [Command])
terminalEvent c te m = case te of
  WritePty bs -> (m, [SendChild c bs])
  SemanticPrompt mark -> case mark.step of
    PromptStart PrimaryPrompt -> atPrompt c m
    PromptStart RightPrompt -> (m, [])
    PromptStart ContinuationPrompt -> (m, [])
    PromptStart SecondaryPrompt -> (m, [])
    InputStart -> (m, [])
    OutputStart line -> outputStarted c line m
    CommandEnd _ _ -> (m, [])
  Bell -> (m, [])
  TitleChanged _ -> (m, [])
  PwdChanged _ -> (m, [])
  ClipboardWrite _ _ -> (m, [])
  Notification _ _ -> (m, [])
  Progress _ -> (m, [])
  ProgramStatus _ -> (m, [])
  RenderHold _ -> (m, [])
  UnknownSequence _ -> (m, [])
  Reset -> (m, [])
  ResizeRequest _ -> (m, [])

-- | The child is at a prompt: the oldest queued submission goes out, or
-- it waits for one.
atPrompt :: ChildId -> Model -> (Model, [Command])
atPrompt c m = case m.child of
  Starting Spawning -> (m, [])
  Starting (Started c') -> ready c'
  Ready _ -> (m, [])
  Busy sub _ -> ready sub.childId
  Exited _ -> (m, [])
  where
    ready c'
      | c' /= c = (m, [])
      | otherwise = case Seq.viewl m.queued of
          Seq.EmptyL -> (m & #child .~ Ready (PromptInfo c), [])
          QueuedInput t Seq.:< rest -> sendInput c t (m & #queued .~ rest)
          -- The child is still at its prompt until it reads this, and one
          -- that ignores it reads what comes after.
          QueuedEnd Seq.:< rest -> second (sendEnd m <>) (atPrompt c (m & #queued .~ rest))

-- | The child runs something. One taken to be at a prompt is not: an input
-- of several lines gets a prompt after each, and a later line now runs, which
-- C-c must reach. The command line is the child's to say, or empty.
outputStarted :: ChildId -> Text -> Model -> (Model, [Command])
outputStarted c line m = case m.child of
  Ready p | p.childId == c -> (m & #child .~ Busy (Submission c line) TypeAhead, [])
  Ready _ -> (m, [])
  Starting _ -> (m, [])
  Busy _ _ -> (m, [])
  Exited _ -> (m, [])

-- | Send an input to a child at a prompt, which is then busy with it.
-- Until M3.7's submission styles, an input is its lines on the terminal.
sendInput :: ChildId -> Text -> Model -> (Model, [Command])
sendInput c t m =
  ( m & #child .~ Busy (Submission c t) TypeAhead,
    [SendChild c (encodeUtf8 t <> "\n")]
  )

-- | Step the editor, and carry out what it asks.
stepEditor :: Time -> EditorInput -> Model -> (Model, [Command])
stepEditor t i m =
  let before = m.editor
      (s', rs) = Editor.step m.settings.plugins t i before
   in requests t before rs (m & #editor .~ s')

-- | The editor's requests, in order: those the model answers at once are
-- stepped where they are, and their own requests follow. The editor as it
-- was before the step is what a submitted input is drawn from.
requests :: Time -> EditorState Void -> [Request Void] -> Model -> (Model, [Command])
requests _ _ [] m = (m, [])
requests t before (r : more) m = case r of
  WantCompletion rev b at -> also (AskCompletions rev b at)
  WantHint rev b -> also (AskHint rev b)
  WantHistory q -> also (AskHistory q)
  Record e -> also (Remember e)
  WantValidity rev b ->
    let (s', rs') = Editor.step m.settings.plugins t (Answer (Validated rev (validity m.settings.plugins rev b))) m.editor
     in requests t before (more <> rs') (m & #editor .~ s')
  Submit txt ->
    let shown = CommitDocs [submitted m.settings.widthMode m.settings.plugins m.settings.theme before]
     in andThen [shown] (submit txt m)
  EndInput -> andThen [] (endInput m)
  Interrupt -> andThen [] (interruptChild m)
  -- The application binds none of its own commands yet, so 'RunApp'
  -- carries 'Void' and cannot come.
  -- The external editor comes with M6.13.
  EditExternally _ _ -> requests t before more m
  where
    also c = second (c :) (requests t before more m)
    andThen cs (m', cs') = second ((cs <> cs') <>) (requests t before more m')

-- | A validator's verdict, as Enter asks for it. One still 'NotReady' when
-- asked again is taken as 'Complete' until the tree behind it can be waited
-- for (M4.15).
validity :: Plugins -> Revision -> Buffer -> Validity
validity p rev b = case p.validate rev b of
  NotReady -> Complete
  Complete -> Complete
  Incomplete i -> Incomplete i
  Invalid d -> Invalid d

-- | A submitted input: sent if the child is at a prompt, queued otherwise.
submit :: Text -> Model -> (Model, [Command])
submit t m = case m.child of
  Ready p -> sendInput p.childId t m
  Starting _ -> queue
  Busy _ _ -> queue
  Exited _ -> (m, [])
  where
    queue = (m & #queued %~ (Seq.|> QueuedInput t), [])

-- | C-d on an empty input: the child's end-of-file character, as its
-- terminal would send it (§6.2), at once, or after the inputs still queued.
endInput :: Model -> (Model, [Command])
endInput m
  | Seq.null m.queued = (m, sendEnd m)
  | otherwise = (m & #queued %~ (Seq.|> QueuedEnd), [])

-- | The child's end-of-file character sent to it, if it has one. One that
-- has not reported its settings yet has a new terminal's, C-d itself.
sendEnd :: Model -> [Command]
sendEnd m = [SendChild c (one eof) | Just c <- [liveChild m.child], Just eof <- [maybe (Just 0x04) (.endOfFile) m.termios]]

-- | C-c: a busy child is interrupted, and what was queued for it is
-- dropped. At a prompt the editor has already cleared the input.
interruptChild :: Model -> (Model, [Command])
interruptChild m = case m.child of
  Busy sub _ -> (m & #queued .~ mempty, [InterruptChild sub.childId])
  Starting (Started c) -> (m & #queued .~ mempty, [InterruptChild c])
  Starting Spawning -> (m & #queued .~ mempty, [])
  Ready _ -> (m, [])
  Exited _ -> (m, [])
