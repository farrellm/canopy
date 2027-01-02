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
import Canopy.App.Event (Event (..), Place (..))
import Canopy.App.Model
import Canopy.Child.Model (ChildEvent (..), ChildFailure (..), ChildId, Launch (sideChannel), SpawnError (..), Termios (..))
import Canopy.Profile (Profile (..), Setup (..))
import Canopy.Session.Block (Block (..), BlockId, BlockStatus, Piece)
import Canopy.Session.Block qualified as Block
import Canopy.Session.Echo (EchoPolicy (CookedChild), Heard (..))
import Canopy.Session.Echo qualified as Echo
import Canopy.Session.Frame (Slice (..), cut)
import Canopy.Session.Frame qualified as Frame
import Canopy.Session.Store (Store)
import Canopy.Session.Store qualified as Store
import Canopy.Session.Submit (Sending (..), SubmitStyle (Bracketed), sending, typedLines)
import Data.ByteString qualified as BS
import Data.Sequence qualified as Seq
import Data.Text qualified as T
import Ghostty.Effectful.Event (PromptKind (..), PromptMark (..), PromptStep (..), TerminalEvent (..))
import Optics ((%), (%~), (.~), (?~), _1)
import Tendril.Editor (Answer (..), EditorInput (..), EditorState, Request (..), Time, millis, verdict)
import Tendril.Editor qualified as Editor
import Tendril.Editor.View (submitted)
import Tendril.Render.Doc (Doc, doc, text)
import Tendril.Term.Input (InputEvent (..), Size, sizeOr)

-- | The model after an event, and what it asks to be done, in order.
update :: Event -> Model -> (Model, [Command])
update ev m = first (keepSecret m) (handle ev m)

-- | What was typed while it was drawn masked is never drawn otherwise, nor
-- entered as an input: if the program stops asking for a password before it is
-- entered, it is dropped. What was typed before it asked is kept, if it was
-- not changed since. An empty input is dropped too, since undo would bring back
-- what was deleted from it (regression 164), and the kill ring and registers
-- are again what they were, since a yank would bring back what was killed
-- (regression 170), also of one that was entered. The model before the event,
-- and after it.
keepSecret :: Model -> Model -> Model
keepSecret before m = case secret of
  Nothing -> m
  Just old
    | masked -> m & #secret .~ secret
    | otherwise -> m & #secret .~ Nothing & #editor %~ Editor.discardSince old
  where
    masked = inputFocus m.child == ToProgram Masked
    changed = m.editor.revision /= before.editor.revision
    secret = m.secret <|> before.editor.state <$ guard (masked && changed)

-- | 'update', but for what 'keepSecret' does.
handle :: Event -> Model -> (Model, [Command])
handle ev m = case ev of
  HostInput _ (Resize sz) -> hostResized sz m
  HostInput t i -> stepEditor t (Host i) m
  HostResized sz -> hostResized sz m
  HostGone -> (m & #done .~ True, [])
  Spawned (Left e) ->
    ( m & #child .~ Exited (NeverStarted e) & #done .~ True,
      [CommitDocs [doc [text ("canopy: cannot start " <> toText @String e.program <> ": " <> e.reason)]]]
    )
  Spawned (Right c) -> case m.child of
    Starting Spawning -> (m & #child .~ Starting (maybe (Started c guessing) (\s -> AwaitingEditor c s False guessing) m.settings.profile.setup), [])
    Starting _ -> (m, [])
    Ready _ -> (m, [])
    Busy _ _ -> (m, [])
    Continuing _ -> (m, [])
    Exiting _ _ -> (m, [])
    Exited _ -> (m, [])
  FromChild ce -> fromChild ce m
  Fed c at tevs ->
    let r@(m', _) = second concat (mapAccumL (flip (terminalEvent c at)) m tevs)
     in andThen (if m'.echoStop then echoStopped c else goOnFeeding c) r
  EchoRead c r
    | liveChild m.child == Just c -> andThen (goOnFeeding c) (echoRead r m)
    | otherwise -> (m, [])
  PasteMode c now
    | liveChild m.child == Just c -> (m & #pastes .~ now, [])
    | otherwise -> (m, [])
  Scrolled c p
    | liveChild m.child == Just c -> scrolled p m
    | otherwise -> (m, [])
  Captured b p -> (m & #store %~ captured m.settings.profile b p, [])
  HoldExpired n
    | n == m.holds -> (m, [EndHold | isJust (liveChild m.child)])
    | otherwise -> (m, [])
  Quiet n
    | n == m.quiets -> wentQuiet m
    | otherwise -> (m, [])
  Looked c set midRow job
    | liveChild m.child /= Just c -> (m, [])
    | Starting (AwaitingEditor _ s True _) <- m.child, ownEditor (set <|> m.termios) -> setUp c s m
    | otherwise -> (refocus set midRow job m, [])
  SetupOverdue c
    | Starting (SettingUp c' _) <- m.child, c' == c -> (m & #child .~ Starting (Started c guessing), setupOutput m <> [CommitDocs [doc [text "canopy: the setup did not work: no prompt with marks came after it"]]])
    | otherwise -> (m, [])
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

-- | A child that is to be set up has gone quiet with its own line editor at a
-- prompt, and the setup is typed there (§7.2). What it wrote before that prompt,
-- such as a banner or what it loaded, is printed, and what follows is not shown.
setUp :: ChildId -> Setup -> Model -> (Model, [Command])
setUp c s m = (m & #child .~ Starting (SettingUp c mempty), [CommitAbovePrompt, LimitSetup c s.within, SendChild c (foldMap typedLines s.typing)])

-- | Whether a terminal with these settings has a line editor: it reads keys, and
-- echoes none.
ownEditor :: Maybe Termios -> Bool
ownEditor = maybe False (\t -> not (t.canonical || t.echo))

-- | Print what a child has written since its setup was typed, if it is still
-- being set up.
setupOutput :: Model -> [Command]
setupOutput m = case m.child of
  Starting (SettingUp _ gone) -> map CommitOutput (toList gone) <> [CommitLoose]
  Starting _ -> []
  Ready _ -> []
  Busy _ _ -> []
  Continuing _ -> []
  Exiting _ _ -> []
  Exited _ -> []

-- | What a child did. An event of a child that is not the current one is
-- dropped.
fromChild :: ChildEvent -> Model -> (Model, [Command])
fromChild ce m = case ce of
  Output c bs -> ifCurrent c (feedNext c (m & #unfed %~ (<> bs)))
  TermiosChanged c t -> ifCurrent c (m & #termios ?~ t, [])
  Failed c f -> ifCurrent c (m, [CommitDocs [doc [text ("canopy: " <> failure f)]]])
  Ended c st ->
    ifCurrent c $
      let (m', cs) = exits
       in (m' & #child .~ Exited (ExitedWith st) & #done .~ True, cs)
  where
    exits = maybe (m, setupOutput m <> looseOutput m) (\(sub, m') -> second (<> looseOutput m) (endBlock sub Nothing m')) (listToMaybe (later <> running))
    running = [(sub, m) | Just sub <- [submission m.child]]
    -- At a prompt, it may have exited in a later line of an input of several,
    -- which ran with no mark of its own (regression 129).
    later = [laterLine p "" m | Ready p <- [m.child], p.unreadAtPrompt > 0]
    ifCurrent c r = if liveChild m.child == Just c then r else (m, [])
    failure = \case
      NoChannel -> "the child has no side channel"
      WriteFailed e -> "cannot write to the child: " <> e
      ReadFailed e -> "cannot read the child: " <> e

-- | Do the second after the first, and its commands after the first's.
andThen :: (Model -> (Model, [Command])) -> (Model, [Command]) -> (Model, [Command])
andThen f (m, cs) = second (cs <>) (f m)

-- | Feed the child's terminal the next slice of the output it has not had: up
-- to a mark's end, say, so that what the mark asks for is done while the
-- terminal shows what it did at the mark (§7.3). The terminal's report on each slice
-- feeds the next. While the echo of an input may be what comes, a slice also
-- ends where that may end (§7.4).
feedNext :: ChildId -> Model -> (Model, [Command])
feedNext c m
  | BS.null m.unfed = (m, [])
  | otherwise =
      let stop = guard (awaitsEcho m) >> Echo.stopAt m.expected (BS.take Frame.sliceLimit m.unfed)
          (now, left, scan') = cut m.scan (maybe id BS.take stop m.unfed)
       in ( m
              & #unfed %~ BS.drop (BS.length now.bytes)
              & #scan .~ scan'
              & #echoStop .~ (isJust stop && BS.null left)
              & (if awaitsEcho m then #expected %~ Echo.fed now.bytes else id),
            [FeedTerminal c now]
          )

-- | Feed the next slice, if there is one.
goOnFeeding :: ChildId -> Model -> (Model, [Command])
goOnFeeding c m = if BS.null m.unfed then outputTaken c m else feedNext c m

-- | The child's terminal has taken what may be the end of an echo. It is, if
-- the profile knows what ends one; otherwise the terminal's text says, which
-- is read before more is fed.
echoStopped :: ChildId -> Model -> (Model, [Command])
echoStopped c m
  | not (awaitsEcho m) = goOnFeeding c m'
  | Echo.bySequence m.expected = andThen (goOnFeeding c) (echoEnded m')
  | otherwise = (m', [ReadEcho c])
  where
    m' = m & #echoStop .~ False

-- | What the child's terminal shows at the end of a line, where an echo may be.
-- What has scrolled away since the prompt came before that. If it is something
-- else, there is none before the next prompt, and what was held back of it is
-- printed. A prompt drawn again that the start of the echo follows is the old
-- one, also if the rest is never found: the child is not at it, however long it
-- is quiet (regression 183).
echoRead :: Maybe Piece -> Model -> (Model, [Command])
echoRead r m
  | not (awaitsEcho m) = (m, [])
  | otherwise = case maybe Other (`Echo.heard` m.expected) shown of
      Unfinished -> (seen, [])
      Whole -> echoEnded m
      Other -> printHeld (seen & #expected %~ Echo.muted)
  where
    shown = plainly . (gone Seq.|>) <$> r
    seen = case m.child of
      Busy sub focus | maybe False (`Echo.begun` m.expected) shown -> m & #child .~ Busy (sub & #redrawn .~ False) focus
      Busy _ _ -> m
      Starting _ -> m
      Ready _ -> m
      Continuing _ -> m
      Exiting _ _ -> m
      Exited _ -> m
    gone = case m.child of
      Busy sub _ -> sub.unshown
      Ready p -> p.scrolledSince
      Continuing _ -> mempty
      Starting _ -> mempty
      Exiting _ _ -> mempty
      Exited _ -> mempty

-- | The text of these rows.
plainly :: Seq Piece -> Text
plainly = Block.plainText . Block.joined

-- | The child has echoed the next line of what it was sent, and what it writes
-- from here on is that line's output, as a mark of the output's start would
-- say. That mark, if it comes, is still what counts. A later line of an input
-- of several gets its block here, with the line as its input.
echoEnded :: Model -> (Model, [Command])
echoEnded m = case m.child of
  Busy sub focus -> goesOn sub focus m'
  Ready p -> let (sub, m'') = laterLine p line m' in goesOn sub TypeAhead m''
  -- It has read the line, and may run it: the next prompt counts it (regression
  -- 180).
  Continuing sub -> goesOn sub TypeAhead m'
  Starting _ -> (m, [])
  Exiting _ _ -> (m, [])
  Exited _ -> (m, [])
  where
    (line, rest) = Echo.ended m.expected
    m' = m & #expected .~ rest & #marks %~ Frame.wentOn
    goesOn sub focus m'' = (goneOn Echoed sub focus m'', [starts])
    -- A line feed alone leaves the cursor in its column, and a carriage return
    -- may follow: output starts at the row's start all the same (regression 182).
    starts = if Echo.bySequence m.expected then MoveWatermark else MoveWatermarkToRow

-- | Print what was held back as a possible echo, unless a mark is still to say
-- whether it is one.
printHeld :: Model -> (Model, [Command])
printHeld m = case m.child of
  Busy sub focus
    | beforeOutput sub && not (markToCome m) -> (m & #child .~ Busy (sub & #unshown .~ mempty) focus, map CommitOutput (toList sub.unshown))
    | otherwise -> (m, [])
  Starting _ -> (m, [])
  Ready p -> (m & #child .~ Ready (p & #unshownSince .~ mempty), map CommitOutput (toList p.unshownSince))
  Continuing _ -> (m, [])
  Exiting _ _ -> (m, [])
  Exited _ -> (m, [])

-- | Whether a mark is to come that says where a submission's output starts.
markToCome :: Model -> Bool
markToCome m = Frame.marksOutput m.marks || Frame.awaitingPromptEnd m.marks

-- | The child's terminal has taken all that the child has written so far. If
-- that may leave canopy waiting for what no mark will say, the quiet timer
-- is set (§6.4); so an idle session has none. While what is typed goes to
-- the running program, the output may have ended that.
outputTaken :: ChildId -> Model -> (Model, [Command])
outputTaken c m
  | liveChild m.child /= Just c = (m, [])
  | holdsQueue m.child m = watchQuiet m
  | otherwise = case m.child of
      Busy sub focus
        | sub.progress == Finished -> (m, [])
        | otherwise -> looks focus m
      Starting Spawning -> (m, [])
      Starting (Started _ t) -> looksAgain t m
      Starting (AwaitingEditor _ s _ t) -> looksAgain t (m & #child .~ Starting (AwaitingEditor c s False t))
      Starting (SettingUp _ _) -> (m, [])
      Ready _ -> (m, [])
      Continuing _ -> (m, [])
      Exiting _ t -> looksAgain t m
      Exited _ -> (m, [])
  where
    looksAgain t = looks t.focus
    looks focus = second (<> [LookAt c | focus /= TypeAhead]) . watchQuiet

-- | Set the quiet timer, in place of the one that is set.
watchQuiet :: Model -> (Model, [Command])
watchQuiet m = let n = m.quiets + 1 in (m & #quiets .~ n, [WatchQuiet n])

-- | The child has written nothing for a while. Whatever has waited for a mark
-- that it may never send goes on:
--
-- * at a prompt with lines of an input still to read, it is not reading
--   them, so what is queued goes out. A child that marks its output would have
--   by now, so a program has taken those lines, and they are forgotten;
-- * a start marked below the prompt that an input was sent at was a new
--   prompt's (regression 159), and if that leaves lines still to read, the
--   child is quiet at it already (regression 165);
-- * a C-d at a continuation prompt was answered with no mark, as zsh does,
--   and the child still asks for more (regression 160);
-- * at a continuation prompt with lines still to read, it is not reading them
--   either, and asks for more (regression 166).
--
-- * a prompt marked where the input was sent, before its echo, was a new one's.
--
-- Otherwise it is running something, which may be reading its terminal: what it
-- has written is shown, though it may yet be the start of an echo, and what
-- scrolled away of it is printed (regression 187).
wentQuiet :: Model -> (Model, [Command])
wentQuiet m = case m.child of
  Busy sub _ -> case sub.progress of
    Sent
      | sub.promptSeen || sub.redrawn -> andThen settledAt (submissionEnds sub m (m & #marks %~ Frame.endOmitted))
      | sub.endedBy == AnyPrompt -> asksForMore (sub & #endedBy .~ NewPrompt)
      | otherwise -> second (<> [LookAt sub.childId]) (printHeld (m & #expected %~ Echo.late))
    Echoed -> (m, [LookAt sub.childId])
    Running -> (m, [LookAt sub.childId])
    Finished -> (m, [])
  Ready _ -> andThen settledAt (printHeld m)
  Starting Spawning -> (m, [])
  Starting (Started c _) -> (m, [LookAt c])
  Starting (AwaitingEditor c s _ t) -> (m & #child .~ Starting (AwaitingEditor c s True t), [LookAt c])
  Starting (SettingUp _ _) -> (m, [])
  Continuing sub
    | heldBack sub m -> asksForMore sub
    | otherwise -> (m, [])
  Exiting c _ -> (m, [LookAt c])
  Exited _ -> (m, [])
  where
    asksForMore sub = nextQueued sub.childId (Continuing (sub & #unread .~ 0)) m

-- | A child that is quiet, if it is at a primary prompt, reads no more lines
-- there.
settledAt :: Model -> (Model, [Command])
settledAt m = case m.child of
  Ready p
    | readingAhead p -> nextQueued p.childId (Ready (p & #settled .~ True & #unreadAtPrompt %~ (if Frame.marksOutput m.marks then const 0 else id))) m
    | otherwise -> (m, [])
  Starting _ -> (m, [])
  Busy _ _ -> (m, [])
  Continuing _ -> (m, [])
  Exiting _ _ -> (m, [])
  Exited _ -> (m, [])

-- | Whether a child at a prompt is taken to be reading more lines of an input
-- of several, each of which it answers with a prompt.
readingAhead :: PromptInfo -> Bool
readingAhead p = p.unreadAtPrompt > 0 && not p.settled

-- | Whether what is queued waits at this submission's continuation prompt, for
-- the child to read the lines that come before it (regression 166).
heldBack :: Submission -> Model -> Bool
heldBack sub m = sub.unread > 0 && not (Seq.null m.queued)

-- | Whether what is queued waits at the prompt that a child in this state is
-- at, for the child to read the lines it was sent before.
holdsQueue :: ChildState -> Model -> Bool
holdsQueue prompt m = case prompt of
  Ready p -> readingAhead p
  Continuing sub -> heldBack sub m
  Starting _ -> False
  Busy _ _ -> False
  Exiting _ _ -> False
  Exited _ -> False

-- | Where what is typed goes, from the settings of the child's terminal and
-- whether its cursor is past the start of a row (§6.4, D26). A program that
-- turned its echo off asks for a password. One that wrote part of a row and
-- stopped has probably asked for something, which is a guess, so what the user
-- said comes before it.
--
-- A child that marks its output and has not marked this submission's runs
-- nothing: its own line editor has the terminal, echo off, at a
-- continuation prompt that it does not mark, say. But a line editor reads keys,
-- so a terminal that reads lines with its echo off is a program's that asks for
-- a password, run by a shell that marks no output's start (regression 167). So
-- is one with its echo off that another process group has than at the prompt,
-- however it reads: a shell gives what it runs a group of its own (regression
-- 169).
--
-- A child that is starting has no submission, and may run a wrapper that asks
-- something (regression 200), or its own line editor at a prompt that it does
-- not mark, which is not typed to unless the user says so. One that is exiting
-- runs what it does at its end, which may ask too (regression 201).
refocus :: Maybe Termios -> Bool -> Bool -> Model -> Model
refocus set midRow job m = case m.child of
  Busy sub _
    | sub.progress == Finished -> m
    | beforeOutput sub && not asksPassword && markToCome m ->
        m & #child .~ Busy sub (if sub.chosen == Just ToRunning then ToProgram Visible else TypeAhead)
    | otherwise -> let t = guess (Typing TypeAhead sub.chosen) in m & #child .~ Busy (sub & #chosen .~ t.chosen) t.focus
  Starting Spawning -> m
  Starting (Started c t) -> m & #child .~ Starting (Started c (unlessEditor t))
  Starting (AwaitingEditor c s quiet t) -> m & #child .~ Starting (AwaitingEditor c s quiet (unlessEditor t))
  Starting (SettingUp _ _) -> m
  Ready _ -> m
  Continuing _ -> m
  Exiting c t -> m & #child .~ Exiting c (guess t)
  Exited _ -> m
  where
    now = set <|> m.termios
    echoes = maybe True (.echo) now
    guess t
      | not echoes && t.chosen /= Just (ToQueue True) = t & #focus .~ ToProgram Masked
      | otherwise = case t.chosen of
          Just ToRunning -> t & #focus .~ ToProgram Visible
          Just (ToQueue _) -> Typing TypeAhead (Just (ToQueue (not echoes)))
          Nothing -> t & #focus .~ (if midRow then ToProgram Visible else TypeAhead)
    unlessEditor t
      | ownEditor now && t.chosen /= Just ToRunning = t & #focus .~ TypeAhead
      | otherwise = guess t
    asksPassword = not echoes && (job || maybe False (.canonical) now)

-- | The user says that what is typed goes the other way. The child is looked at
-- to say whether it is masked.
toggleFocus :: Model -> (Model, [Command])
toggleFocus m = case m.child of
  Busy sub focus
    | sub.progress == Finished -> (m, [])
    | otherwise -> (m & #child .~ Busy (sub & #chosen ?~ other focus) focus, [LookAt sub.childId])
  Starting Spawning -> (m, [])
  Starting (Started c t) -> (m & #child .~ Starting (Started c (toggled t)), [LookAt c])
  Starting (AwaitingEditor c s quiet t) -> (m & #child .~ Starting (AwaitingEditor c s quiet (toggled t)), [LookAt c])
  Starting (SettingUp _ _) -> (m, [])
  Ready _ -> (m, [])
  Continuing _ -> (m, [])
  Exiting c t -> (m & #child .~ Exiting c (toggled t), [LookAt c])
  Exited _ -> (m, [])
  where
    toggled t = t & #chosen ?~ other t.focus
    other = \case
      TypeAhead -> ToRunning
      ToProgram Visible -> ToQueue False
      ToProgram Masked -> ToQueue True

-- | What the child's terminal reported. Replies to the child's queries go
-- back to it, and the prompt marks say what it is doing (§7.3). The rest is
-- for later steps: the title, the clipboard and the bell (M6).
terminalEvent :: ChildId -> Place -> TerminalEvent -> Model -> (Model, [Command])
terminalEvent c at te m = case te of
  WritePty bs -> (m, [SendChild c bs])
  SemanticPrompt mark
    | liveChild m.child == Just c -> promptMark c at mark.step m
    | otherwise -> (m, [])
  Bell -> (m, [])
  TitleChanged _ -> (m, [])
  PwdChanged _ -> (m, [])
  ClipboardWrite _ _ -> (m, [])
  Notification _ _ -> (m, [])
  Progress _ -> (m, [])
  ProgramStatus _ -> (m, [])
  -- A program that dies holding would freeze what is drawn of the next.
  RenderHold True -> let n = m.holds + 1 in (m & #holds .~ n, [LimitHold n])
  RenderHold False -> (m & #holds %~ (+ 1), [])
  UnknownSequence _ -> (m, [])
  Reset -> (m, [])
  ResizeRequest _ -> (m, [])

-- | A mark of the current child's.
--
-- The watermark, where the next block's output starts, is moved by each mark
-- up to the output's own start: a prompt's start, its end, and @C@. So it is
-- right for a child that sends all of them. For one that sends no @C@ the end
-- of its echo of the input does as much (§7.4).
-- Output that is no block's, below the watermark at a primary prompt's start,
-- is printed before it moves.
promptMark :: ChildId -> Place -> PromptStep -> Model -> (Model, [Command])
promptMark c at step m = case step of
  PromptStart PrimaryPrompt -> primaryPrompt c at m & _1 % #marks %~ Frame.promptStarted
  PromptStart RightPrompt -> (m, [])
  PromptStart ContinuationPrompt -> continuationPrompt c at m
  PromptStart SecondaryPrompt -> continuationPrompt c at m
  -- What runs has started its output, which the watermark stays at.
  InputStart -> (promptDrawn (m & #marks %~ Frame.promptEnded), [MoveWatermark | all (\sub -> beforeOutput sub && not sub.redrawn) (submission m.child)])
  OutputStart line -> outputStarted c line (m & #marks %~ Frame.outputStarted)
  CommandEnd code err -> commandEnded at (statusOf code err) (m & #marks %~ Frame.outputEnded)
  where
    -- A start seen before it was this prompt's.
    promptDrawn m' = case m'.child of
      Busy sub focus -> m' & #child .~ Busy (sub & #promptSeen .~ False) focus
      Starting _ -> m'
      Ready _ -> m'
      Continuing _ -> m'
      Exiting _ _ -> m'
      Exited _ -> m'
    statusOf code err = case code of
      Just 0 -> Just Block.Succeeded
      Just _ -> Just Block.Failed
      Nothing | err /= "" -> Just Block.Failed
      Nothing -> Nothing

-- | A primary prompt: the child is done with its submission, whose block ends
-- here if no mark ended it before. The oldest queued submission goes out, or
-- the child waits for one.
--
-- A shell also draws its prompt again, marks and all (at a resize, say), and
-- sending at the old one would be early (regression 119). It draws it where
-- it was, while a new prompt is below the input's row. So from a child that
-- marks its output, a prompt with no such mark since the submission is the
-- old one unless it is below the watermark: a shell sends neither @C@ nor @D@
-- for a comment or a syntax error (regression 123). On the alternate screen,
-- which a program killed there leaves on, the row says nothing, and the prompt
-- is taken for a new one: the other mistake never sends (regression 131).
--
-- Once the child has echoed the input it has read it, so any prompt is a new
-- one (§7.4). Until then, one where the input was sent may be the old one drawn
-- again, also from a child that marks only prompts and after a blank input:
-- the echo says so, or its not coming that it was a new one (regression 175).
-- Where no echo is looked for, any such prompt is new.
--
-- A shell may also mark one prompt's start twice, and an input queued goes
-- out at the first. So, from any child, a start before the prompt's end is
-- the same prompt's (regression 124). That input's echo may put the second
-- start on a lower row (regression 125), so a lower one is a new prompt only
-- from a child that has never marked a prompt's end, and need not. Before its
-- first prompt has ended or gone on to output, that is not known: whether the
-- lower start was a new one's is said by the next mark, or by none coming
-- (regression 159). The watermark stays until then, above what may be output.
--
-- At a prompt, a new one is for a later line of an input of several, which
-- ran with no mark of its own. The line gets a block, as one that marks its
-- output does (regression 127).
primaryPrompt :: ChildId -> Place -> Model -> (Model, [Command])
primaryPrompt c at m = case m.child of
  -- What its setup has written is not shown.
  Starting (SettingUp _ _) -> second (MoveWatermark :) (nowAtPrompt c 0 m)
  Starting _ -> atPrompt c 0 m m
  Ready p
    | p.unreadAtPrompt > 0 && at /= NotBelow && not samePrompt -> uncurry ends (laterLine p "" m)
    | otherwise -> (m, looseOutput m <> [MoveWatermark])
  Busy sub focus
    | sub.progress == Sent && (samePrompt || (at == NotBelow && Frame.marksOutput m.marks && sub.endedBy == NewPrompt)) -> (m, [MoveWatermark])
    | sub.progress == Sent && at == NotBelow && awaitsEcho m -> (m & #child .~ Busy (sub & #redrawn .~ True) focus, [])
    | sub.progress == Sent && Frame.maybeSamePrompt m.marks -> (m & #child .~ Busy (sub & #promptSeen .~ True) focus, [])
    | otherwise -> ends sub m
  Continuing sub -> ends sub m
  -- It was drawn before the child read the end of its inputs.
  Exiting _ _ -> (m, looseOutput m <> [MoveWatermark])
  Exited _ -> (m, [])
  where
    -- Its start was marked, and not yet its end.
    samePrompt = Frame.samePrompt (at == NotBelow) m.marks
    ends sub = submissionEnds sub m

-- | A submission ends at a new primary prompt, which is for the line after the
-- last that the child read. The model as the prompt found it says what the
-- child has written of the prompt.
submissionEnds :: Submission -> Model -> Model -> (Model, [Command])
submissionEnds sub found m = andThen (atPrompt sub.childId (lineRead (sub.ahead + sub.unread)) found) (endBlock sub Nothing m)

-- | The child is at a new primary prompt, with so many lines sent and not read.
atPrompt :: ChildId -> Word -> Model -> Model -> (Model, [Command])
atPrompt c left found m = second ((looseOutput found <> [MoveWatermark]) <>) (nowAtPrompt c left m)

-- | The same, with nothing done about what the child wrote before it.
nowAtPrompt :: ChildId -> Word -> Model -> (Model, [Command])
nowAtPrompt c left m = nextQueued c (Ready (PromptInfo c left mempty mempty False)) (m & #expected %~ Echo.atPrompt left)

-- | A continuation prompt: the child has read a line and wants more. It wants
-- it of the user once it has read every line it was sent, and then the oldest
-- queued input goes out as more of the submission (regression 120).
--
-- Shells mark the later lines of a primary prompt the same way, as they draw
-- it, and bash draws only its last line again. So one between a primary
-- prompt's marks, or at a primary prompt when the child has read every line,
-- is part of that prompt (regression 122). So is one on the watermark's row or
-- above it, since the line it would continue ends above it (regression 126),
-- unless it answers a C-d, which ends no line. On the alternate screen the row
-- says nothing, and it is taken for a continuation prompt (regression 134).
--
-- A child that never marks a prompt's end, as kitty's shell integration does
-- not, always seems to be drawing one. From it, one that is below is taken for
-- a continuation prompt (regression 132): the other mistake never sends.
--
-- After the echo of the line, the watermark is where that ended, which is where
-- the continuation prompt is, and the row says nothing.
continuationPrompt :: ChildId -> Place -> Model -> (Model, [Command])
continuationPrompt c at m = case m.child of
  Busy sub focus
    | not (beforeOutput sub) -> (m, [])
    -- Whose prompt it is in is not known yet, so the watermark stays above what
    -- may be output (regression 172).
    | inPrimary && sub.promptSeen -> (m, [])
    | inPrimary || (at == NotBelow && sub.progress == Sent && sub.endedBy /= AnyPrompt) -> (m, [MoveWatermark])
    | sub.unread > 1 -> let (sub', m') = uncurry lineAnswered (echoed sub m) in (m' & #child .~ Busy (sub' & #progress .~ Sent) focus, [MoveWatermark])
    | otherwise -> uncurry asks (echoed sub m)
  -- A later line of an input of several, which was taken to have ended at
  -- the prompt after an earlier one. The lines after it are still counted, so
  -- that the last of them can be continued too (regression 128).
  Ready p
    | continues && p.unreadAtPrompt > 0 -> uncurry asks (uncurry echoed (laterLine p "" m))
    | otherwise -> (m, [MoveWatermark])
  Continuing sub
    | continues && sub.unread > 0 -> asks sub m
    | otherwise -> (m, [MoveWatermark])
  Starting _ -> (m, [])
  Exiting _ _ -> (m, [MoveWatermark])
  Exited _ -> (m, [])
  where
    -- It follows a line, and is no part of a primary prompt.
    continues = not inPrimary && at /= NotBelow
    inPrimary = Frame.withinPrompt m.marks
    asks sub m' = let (sub', m'') = lineAnswered sub m' in second (MoveWatermark :) (nextQueued c (Continuing sub') m'')

-- | A prompt for more says that the child has read one more line of the
-- submission: the echo to come is that of the next.
lineAnswered :: Submission -> Model -> (Submission, Model)
lineAnswered sub m = (sub & #unread .~ left, m & #expected %~ Echo.atPrompt left)
  where
    left = lineRead sub.unread

-- | The child's output starts: it runs something. One taken to be at a prompt
-- is not: an input of several lines gets a prompt after each, and a later line
-- now runs, which C-c must reach (regression 116). Its command line is the
-- child's to say, or empty.
outputStarted :: ChildId -> Text -> Model -> (Model, [Command])
outputStarted c line m = case m.child of
  Ready p -> unasked (laterLine p line m)
  Busy sub focus -> case sub.progress of
    Sent -> runs sub focus m
    Echoed -> runs sub focus m
    Running -> (m, [])
    Finished -> unasked (opened c line m)
  Continuing sub -> runs sub TypeAhead m
  Starting _ -> (m, [])
  -- What it writes at its end, below the prompt.
  Exiting _ _ -> (m, looseOutput m <> [MoveWatermark])
  Exited _ -> (m, [])
  where
    unasked (sub, m') = runs sub TypeAhead m'
    runs sub focus m' = (goneOn Running sub focus m', [MoveWatermark])

-- | The child has read the submission's input, and is this far on with it.
goneOn :: Progress -> Submission -> InputFocus -> Model -> Model
goneOn to sub focus m = m' & #child .~ Busy (sub' & #progress .~ to & #promptSeen .~ False) focus
  where
    (sub', m') = echoed sub m

-- | What the child has written of a submission so far was the echo of its
-- input, and is dropped from its block. The child has read that, so a prompt
-- marked before it was the old one, drawn again (regression 181).
echoed :: Submission -> Model -> (Submission, Model)
echoed sub m = (sub & #unshown .~ mempty & #redrawn .~ False, m & #store %~ Store.restart sub.block)

-- | The child finished its submission, and says how, if it does. It is at a
-- prompt only once it marks one. At a prompt, a later line of an input of
-- several ended with no start marked: a shell says so of a syntax error
-- (regression 127).
--
-- A prompt's text may hold the mark (a @PS1@ that starts with it), and is then
-- drawn again with it. So from a child with an input that it has said nothing
-- of, one no lower than the input is the last command's, as a prompt there is
-- the old one (regression 144).
commandEnded :: Place -> Maybe BlockStatus -> Model -> (Model, [Command])
commandEnded at said m = case m.child of
  Busy sub _
    | sub.progress == Sent && at == NotBelow && sub.endedBy == NewPrompt -> (m, [])
    | otherwise -> ends sub m
  Continuing sub -> ends sub m
  Starting _ -> (m, [])
  Ready p
    | p.unreadAtPrompt > 0 -> let (sub, m') = laterLine p "" m in ends sub m'
    | otherwise -> (m, [])
  Exiting _ _ -> (m, [])
  Exited _ -> (m, [])
  where
    ends sub m' = endBlock sub said m' & _1 % #child .~ Busy (sub & #progress .~ Finished) TypeAhead

-- | A submission's block ends here, if it has not already: its output is
-- captured, after what was held back of it is printed, and its status is what
-- the child said, or what the profile makes of the output.
endBlock :: Submission -> Maybe BlockStatus -> Model -> (Model, [Command])
endBlock sub said m = case sub.progress of
  Finished -> (m, [])
  Sent -> ends
  Echoed -> ends
  Running -> ends
  where
    ends =
      ( m & #store %~ Store.finish sub.block (fromMaybe Block.Unknown said),
        map CommitOutput (toList sub.unshown) <> [CaptureOutput sub.block]
      )

-- | The rest of a block's output, stored. If the child did not say how the
-- block ended, the profile may, from the whole of its output.
captured :: Profile -> BlockId -> Maybe Piece -> Store -> Store
captured p b rest st = maybe st' (\s -> Store.finish b s st') $ do
  recognise <- p.recognise
  whole <- Store.block b st'
  guard (whole.status == Just Block.Unknown)
  pure (recognise (Block.plainText (Block.content whole)))
  where
    st' = maybe id (Store.append b) rest st

-- | Rows of the child's output that scrolled away: printed now, and stored if
-- they are a block's. A prompt's text, or the echo of more of an input, is
-- neither. Nor is the echo of an input a child runs, once it marks its
-- output's start. So from a child that marks it, what comes before is held
-- back until it does, or the block ends. From one that does not, it is until
-- the echo ends, or there is more of it than that would have.
--
-- A child that marks no prompt's end always seems to be drawing its prompt.
-- What scrolls away goes from the prompt's start on, so the prompt has gone
-- with it: something else is being written there, a background job's output,
-- say, and so is the rest of it, still on the screen (regression 152).
scrolled :: Piece -> Model -> (Model, [Command])
scrolled p m = case m.child of
  Starting (SettingUp c gone) -> (m & #child .~ Starting (SettingUp c (gone Seq.|> p)), [])
  Starting _ -> loose
  -- It may be a later line's of an input of several, which gets its block only
  -- at the next mark (regression 148).
  Ready q
    -- Its echo, perhaps, is held back as an input's is (regression 184).
    | hidesEcho m && not (outgrown (q.scrolledSince Seq.|> p)) ->
        (m & #child .~ Ready (q & #scrolledSince %~ (Seq.|> p) & #unshownSince %~ (Seq.|> p)), [])
    | not (Seq.null q.unshownSince) -> andThen (scrolled p) (printHeld (m & #expected %~ Echo.muted))
    | q.unreadAtPrompt > 0 && not promptText -> (pastPrompt & #child .~ Ready (q & #scrolledSince %~ (Seq.|> p)), [CommitOutput p])
    | otherwise -> loose
  Busy sub focus -> case sub.progress of
    Sent
      | markToCome m || awaitsEcho m && not (outgrown (sub.unshown Seq.|> p)) -> held sub focus
      | otherwise -> printHeld (fst (held sub focus) & #expected %~ Echo.muted)
    -- The lines after it are not echoed among its output.
    Echoed
      | markToCome m -> held sub focus & _1 % #expected %~ Echo.muted
      | otherwise -> (stored sub & #expected %~ Echo.muted, [CommitOutput p])
    Running -> (stored sub, [CommitOutput p])
    Finished -> loose
  Continuing _ -> (m, [])
  Exiting _ _ -> loose
  Exited _ -> (m, [])
  where
    promptText = Frame.drawingPrompt m.marks && not (Frame.omitsPromptEnd m.marks)
    pastPrompt = m & #marks %~ Frame.wentOn
    loose = if promptText then (m, []) else (pastPrompt, [CommitOutput p])
    stored sub = m & #store %~ Store.append sub.block p
    held sub focus = (stored sub & #child .~ Busy (sub & #unshown %~ (Seq.|> p)) focus, [])
    outgrown ps = Echo.outgrownBy (plainly ps) m.expected

-- | Print what the child has written since the watermark that is no block's,
-- unless it is a prompt.
looseOutput :: Model -> [Command]
looseOutput m = [CommitLoose | not (Frame.drawingPrompt m.marks)]

-- | What is running, while a submission is.
submission :: ChildState -> Maybe Submission
submission = \case
  Busy sub _ -> Just sub
  Continuing sub -> Just sub
  Starting _ -> Nothing
  Ready _ -> Nothing
  Exiting _ _ -> Nothing
  Exited _ -> Nothing

-- | The child is at a prompt, in this state: the oldest queued submission goes
-- out, or it waits for one. At a prompt that it is taken to be going on from, to
-- the next line of an input of several, nothing goes out: that would be read
-- after those lines, so its block would have a later line's output (regression
-- 157). Nor does it at a continuation prompt with such lines (regression 166).
nextQueued :: ChildId -> ChildState -> Model -> (Model, [Command])
nextQueued c prompt m
  | holdsQueue prompt m = (m & #child .~ prompt, [])
  | otherwise = case Seq.viewl m.queued of
      Seq.EmptyL -> (m & #child .~ prompt, [])
      QueuedInput t shown Seq.:< rest -> sendInput c prompt t shown (m & #queued .~ rest)
      -- At a continuation prompt it ends the submission, so what comes after waits
      -- for the prompt that answers it, or would be taken for more of the same one
      -- (regression 133).
      QueuedEnd Seq.:< rest
        | onChannel m -> endAtPrompt (m & #child .~ prompt)
        | Just sub <- submission prompt, end@(_ : _) <- sendEnd m -> endUnfinished sub end (m & #queued .~ rest)
        -- The child is still at its prompt until it reads this, and one that
        -- ignores it reads what comes after.
        | otherwise -> second (sendEnd m <>) (nextQueued c prompt (m & #queued .~ rest))

-- | C-d at a continuation prompt, sent by these commands: the child is busy
-- with it until a prompt of either kind answers it, or it goes quiet, since zsh
-- answers with no mark. It is one more thing for the child to read, as a line
-- is.
endUnfinished :: Submission -> [Command] -> Model -> (Model, [Command])
endUnfinished sub end m =
  second (end <>) . watchQuiet $
    m
      & #marks %~ Frame.abandoned
      & #expected .~ Echo.noEchoes
      & #child .~ Busy (sub & #progress .~ Sent & #unread %~ (+ 1) & #endedBy .~ AnyPrompt) TypeAhead

-- | Send an input to a child at this prompt, which is then busy with it: a new
-- block, or more of the submission that the child asked to continue, sent as
-- the profile says. More of a submission is read after the lines of it still
-- unread, so its own are counted with those (regression 130). The lines of an
-- earlier input that are still unread are kept apart (regression 158). It is
-- printed, as it is drawn, only now, so that it is below the output of what ran
-- before it (regression 142). A quiet timer that is set is for output from
-- before it, and no longer counts (regression 168).
--
-- One with a line longer than a child that reads cooked lines can be sent is
-- refused, and the child is still at its prompt.
sendInput :: ChildId -> ChildState -> Text -> Doc -> Model -> (Model, [Command])
sendInput c prompt t shown m
  | cooked && any ((> longestCooked) . BS.length . encodeUtf8) typed =
      second (CommitDocs [shown, doc [text "canopy: not sent: the child reads at most 4095 bytes a line"]] :) (nextQueued c prompt m)
  | otherwise =
      ( m'
          & #quiets %~ (+ 1)
          & #rawNoticed %~ (|| isRaw)
          & #expected .~ Echo.andThen echo (Echo.atPrompt (maybe 0 (.unread) unfinished) m.expected)
          & #child .~ Busy (sub & #progress .~ Sent & #unread %~ (+ fromIntegral (length typed)) & #endedBy .~ (if T.null (T.strip t) then AnyPrimary else NewPrompt)) TypeAhead,
        [CommitDocs [doc [text "canopy: the child does not read cooked lines, so its echo is looked for instead"]] | isRaw && not m.rawNoticed]
          <> (CommitDocs [shown] : [NotePrompt c | isNothing unfinished])
          <> map (sendBy (if cooked then SendUnechoed else SendChild) c) ways
      )
  where
    -- Whether the line discipline is to be had not to echo it, as the profile
    -- says of a child that reads cooked lines, unless this one does not now.
    linesNow = maybe True (.canonical) m.termios
    asCooked = typedAtIt && m.settings.profile.echoes == CookedChild
    cooked = asCooked && linesNow
    isRaw = asCooked && not linesNow
    typedAtIt = any onTerminal ways
    onTerminal = \case
      Typed _ -> True
      Pasted _ -> True
      Framed _ -> False
    echo = if typedAtIt then Echo.ofLines m.settings.profile.echoes linesNow typed else Echo.noEchoes
    unfinished = submission prompt
    (sub, m') = case unfinished of
      Nothing -> first (#ahead .~ left) (opened c t m)
      Just s -> (s, m & #store %~ Store.continue s.block t)
    left = case prompt of
      Ready p -> p.unreadAtPrompt
      Starting _ -> 0
      Busy _ _ -> 0
      Continuing _ -> 0
      Exiting _ _ -> 0
      Exited _ -> 0
    (ways, typed) = sending m.settings.profile.submit (takesPastes m) (isJust unfinished) t

-- | The most bytes in a line, without its end, that a child which reads cooked
-- lines gets: Linux's line discipline drops the rest.
longestCooked :: Int
longestCooked = 4095

-- | What sends this to the child, with what sends it typed bytes.
sendBy :: (ChildId -> ByteString -> Command) -> ChildId -> Sending -> Command
sendBy typedBy c = \case
  Typed bs -> typedBy c bs
  Pasted t -> PasteToChild c t
  Framed t -> SubmitToChild c t

-- | Whether a paste may be bracketed: the child's line editor asked for that,
-- and has the terminal. A program that was killed may leave the mode on, and
-- one that reads cooked lines would get the brackets as text.
takesPastes :: Model -> Bool
takesPastes m = m.pastes && maybe True (not . (.canonical)) m.termios

-- | A submission of a new block with this input, of which the child has
-- nothing left to read.
opened :: ChildId -> Text -> Model -> (Submission, Model)
opened c t m =
  let (b, st) = Store.open t m.store
   in (Submission {childId = c, block = b, progress = Sent, unread = 0, ahead = 0, promptSeen = False, redrawn = False, endedBy = NewPrompt, unshown = mempty, chosen = Nothing}, m & #store .~ st)

-- | The next of the lines the child had still to read at this prompt, which it
-- turns out to have gone on to: a submission of its own block, with this
-- input, what it has written that scrolled away, and those lines still to
-- read.
laterLine :: PromptInfo -> Text -> Model -> (Submission, Model)
laterLine p t m = (sub & #unread .~ p.unreadAtPrompt & #unshown .~ p.unshownSince, m' & #store %~ \st -> foldl' (flip (Store.append sub.block)) st p.scrolledSince)
  where
    (sub, m') = opened p.childId t m

-- | The lines still to read, once the child has read one more.
lineRead :: Word -> Word
lineRead n = if n > 0 then n - 1 else 0

-- | Step the editor, and carry out what it asks.
stepEditor :: Time -> EditorInput -> Model -> (Model, [Command])
stepEditor t i m =
  let before = m.editor
      (s', rs) = Editor.step m.settings.plugins t i before
   in requests t before rs (m & #editor .~ s')

-- | The editor's requests, in order: those the model answers at once are
-- stepped where they are, and their own requests follow. The editor as it
-- was before the step is what a submitted input is drawn from. What is typed for
-- the running program is no input, and may be a password: it is not kept in the
-- history, and nothing is asked about it.
requests :: Time -> EditorState AppCommand -> [Request AppCommand] -> Model -> (Model, [Command])
requests _ _ [] m = (m, [])
requests t before (r : more) m = case r of
  WantCompletion rev b at -> ofInput (AskCompletions rev b at)
  WantHint rev b -> ofInput (AskHint rev b)
  WantHistory q -> also (AskHistory q)
  Record e -> ofInput (Remember e)
  -- Until the tree behind the validator can be waited for (M4.15).
  WantValidity rev b ->
    let (s', rs') = Editor.step m.settings.plugins t (Answer (Validated rev (verdict m.settings.plugins rev b))) m.editor
     in requests t before (more <> rs') (m & #editor .~ s')
  Submit txt ->
    andThen next (enterInput txt (submitted m.settings.widthMode m.settings.plugins m.settings.theme before) m)
  EndInput -> andThen next (endInput m)
  Interrupt -> andThen next (interruptChild m)
  RunApp ToggleFocus -> andThen next (toggleFocus m)
  -- The external editor comes with M6.13.
  EditExternally _ _ -> next m
  where
    next = requests t before more
    also c = second (c :) (next m)
    ofInput c = if inputFocus m.child == TypeAhead then also c else next m

-- | A submitted input, and how it is drawn: sent if the child is at a prompt,
-- queued otherwise, also at one that it is taken to be going on from. What the
-- child wrote at its prompt meanwhile is no part of the input's block. What is
-- typed for the running program is sent to it at once, as a terminal would, and
-- is no input: the child's terminal echoes it, so it is in its output. An input
-- that the profile refuses is neither sent nor queued (§7.2), nor is one after
-- the end of the side channel, which is closed (regression 198).
enterInput :: Text -> Doc -> Model -> (Model, [Command])
enterInput t shown m
  | Exiting _ _ <- m.child, isInput = notSent "its input was ended, and it is exiting"
  | isInput, Just why <- m.settings.profile.refuse t = notSent why
  | ToProgram _ <- inputFocus m.child, Just c <- liveChild m.child = answers (map (sendBy SendChild c) (fst (sending Bracketed (takesPastes m) False t))) m
  | holdsQueue m.child m = queue
  | otherwise = case m.child of
      -- A child that does not mark its prompt's end has drawn it by now. What
      -- it wrote on the rows below may be something else's (regression 186).
      Ready p -> second ((if Frame.drawingPrompt m.marks then [CommitBelowPrompt] else looseOutput m) <>) (sendInput p.childId m.child t shown (m & #marks %~ Frame.wentOn))
      -- Nor may it mark the end of a prompt for more (regression 185).
      Continuing sub -> second (CommitBelowPrompt :) $ sendInput sub.childId m.child t shown m
      Starting _ -> queue
      Busy _ _ -> queue
      Exiting _ _ -> (m, [])
      Exited _ -> (m, [])
  where
    queue = (m & #queued %~ (Seq.|> QueuedInput t shown), [])
    isInput = inputFocus m.child == TypeAhead
    notSent why = (m, [CommitDocs [shown, doc [text ("canopy: not sent: " <> why)]]])

-- | Send the running program what was typed for it. It may take that and write
-- nothing, as one that reads a password does, so the quiet timer is set, to
-- look whether it still asks (regression 174).
answers :: [Command] -> Model -> (Model, [Command])
answers cs m = second (cs <>) (watchQuiet m)

-- | C-d on an empty input: the child's end-of-file character, as its
-- terminal would send it (§6.2), at once if it is for the running program, or
-- after the inputs still queued. A child that is sent its inputs on a side
-- channel reads no end of them on its terminal, which is the running program's.
-- So there its channel is closed, once the child is at its prompt.
endInput :: Model -> (Model, [Command])
endInput m
  | inputFocus m.child /= TypeAhead = answers (sendEnd m) m
  | Seq.null m.queued = case m.child of
      Continuing sub
        | onChannel m -> endAtPrompt m
        | end@(_ : _) <- sendEnd m -> endUnfinished sub end m
        | otherwise -> (m, [])
      Starting _ -> endAtPrompt m
      Ready _ -> endAtPrompt m
      Busy _ _ | onChannel m -> queue
      Busy _ _ -> (m, sendEnd m)
      Exiting _ _ -> (m, [])
      Exited _ -> (m, [])
  | otherwise = queue
  where
    queue = (m & #queued %~ (Seq.|> QueuedEnd), [])

-- | End the input of a child at its prompt: its side channel's, if it has one,
-- or its terminal's. Nothing is read after the end of a side channel, so what is
-- queued is dropped, an unfinished input's block ends, and the child is exiting.
endAtPrompt :: Model -> (Model, [Command])
endAtPrompt m
  | onChannel m,
    Just c <- liveChild m.child =
      let (m', cs) = maybe (m, []) (\sub -> endBlock sub Nothing m) (submission m.child)
       in (m' & #queued .~ mempty & #child .~ Exiting c guessing, cs <> [EndSubmissions c])
  | otherwise = (m, sendEnd m)

-- | Whether the child has a side channel, which its inputs are sent on.
onChannel :: Model -> Bool
onChannel m = m.settings.launch.sideChannel

-- | The child's end-of-file character sent to it, if it has one. One that
-- has not reported its settings yet has a new terminal's, C-d itself.
sendEnd :: Model -> [Command]
sendEnd m = [SendChild c (one eof) | Just c <- [liveChild m.child], Just eof <- [maybe (Just 0x04) (.endOfFile) m.termios]]

-- | C-c: a busy child is interrupted, and what was queued for it is
-- dropped, with the lines it has not read. So is one that asks for more of an
-- input, which gives the input up. At a primary prompt the editor has already
-- cleared the input, and the child is left alone, unless it has lines of an
-- earlier input still to read, one of which it may be running (regression 161).
-- That one is still counted, so that its output is in a block (regression 173).
-- Nor is one left alone whose side channel was closed there: it is exiting, which
-- its threads may keep it from (regression 191).
interruptChild :: Model -> (Model, [Command])
interruptChild m = case m.child of
  Busy sub focus -> interrupted sub focus
  Continuing sub -> interrupted sub TypeAhead
  Starting _ -> (m & #queued .~ mempty, map InterruptChild (maybeToList (liveChild m.child)))
  Ready p
    | p.unreadAtPrompt > 0 -> (m & #queued .~ mempty & #expected .~ Echo.noEchoes & #child .~ Ready (p & #unreadAtPrompt .~ 1), [InterruptChild p.childId])
    | otherwise -> (m, [])
  Exiting c _ -> (m, [InterruptChild c])
  Exited _ -> (m, [])
  where
    interrupted sub focus =
      ( m & #queued .~ mempty & #expected .~ Echo.noEchoes & #marks %~ Frame.abandoned & #child .~ Busy (sub & #unread .~ 0 & #ahead .~ 0 & #endedBy .~ AnyPrimary) focus,
        [InterruptChild sub.childId]
      )
