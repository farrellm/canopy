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
import Canopy.Child.Model (ChildEvent (..), ChildFailure (..), ChildId, SpawnError (..), Termios (..))
import Canopy.Profile (Profile (..))
import Canopy.Session.Block (Block (..), BlockId, BlockStatus, Piece)
import Canopy.Session.Block qualified as Block
import Canopy.Session.Frame (cut)
import Canopy.Session.Frame qualified as Frame
import Canopy.Session.Store (Store)
import Canopy.Session.Store qualified as Store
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
    Continuing _ -> (m, [])
    Exited _ -> (m, [])
  FromChild ce -> fromChild ce m
  Fed c at tevs -> andThen (feedNext c) (second concat (mapAccumL (flip (terminalEvent c at)) m tevs))
  Scrolled c p
    | liveChild m.child == Just c -> scrolled p m
    | otherwise -> (m, [])
  Captured b p -> (m & #store %~ captured m.settings.profile b p, [])
  HoldExpired n
    | n == m.holds -> (m, [EndHold | isJust (liveChild m.child)])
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
    exits = maybe (m, looseOutput m) (\(sub, m') -> second (<> looseOutput m) (endBlock sub Nothing m')) (listToMaybe (later <> running))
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
-- feeds the next.
feedNext :: ChildId -> Model -> (Model, [Command])
feedNext c m
  | BS.null m.unfed = (m, [])
  | otherwise =
      let (now, rest, scan') = cut m.scan m.unfed
       in (m & #unfed .~ rest & #scan .~ scan', [FeedTerminal c now])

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
-- right for a child that sends all of them, and close for one that sends
-- fewer, whose output then starts with its echo of the input until M3.8.
-- Output that is no block's, below the watermark at a primary prompt's start,
-- is printed before it moves.
promptMark :: ChildId -> Place -> PromptStep -> Model -> (Model, [Command])
promptMark c at step m = case step of
  PromptStart PrimaryPrompt -> primaryPrompt c at m & _1 % #marks %~ Frame.promptStarted
  PromptStart RightPrompt -> (m, [])
  PromptStart ContinuationPrompt -> continuationPrompt c at m
  PromptStart SecondaryPrompt -> continuationPrompt c at m
  -- What runs has started its output, which the watermark stays at.
  InputStart -> (m & #marks %~ Frame.promptEnded, [MoveWatermark | all ((== Sent) . (.progress)) (submission m.child)])
  OutputStart line -> outputStarted c line (m & #marks %~ Frame.outputStarted)
  CommandEnd code err -> commandEnded at (statusOf code err) (m & #marks %~ Frame.outputEnded)
  where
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
-- is taken for a new one: the other mistake never sends (regression 131). For
-- one that marks only prompts, any is new, until M3.8's echo can say.
--
-- A shell may also mark one prompt's start twice, and an input queued goes
-- out at the first. So, from any child, a start before the prompt's end is
-- the same prompt's (regression 124). That input's echo may put the second
-- start on a lower row (regression 125), so a lower one is a new prompt only
-- from a child that has never marked a prompt's end, and need not.
--
-- At a prompt, a new one is for a later line of an input of several, which
-- ran with no mark of its own. The line gets a block, as one that marks its
-- output does (regression 127).
primaryPrompt :: ChildId -> Place -> Model -> (Model, [Command])
primaryPrompt c at m = case m.child of
  Starting _ -> atPrompt 0 m
  Ready p
    | p.unreadAtPrompt > 0 && at /= NotBelow && not samePrompt -> uncurry ends (laterLine p "" m)
    | otherwise -> (m, looseOutput m <> [MoveWatermark])
  Busy sub _
    | sub.progress == Sent && (samePrompt || (at == NotBelow && Frame.marksOutput m.marks && sub.endedBy == NewPrompt)) -> (m, [MoveWatermark])
    | otherwise -> ends sub m
  Continuing sub -> ends sub m
  Exited _ -> (m, [])
  where
    -- Its start was marked, and not yet its end.
    samePrompt = Frame.samePrompt (at == NotBelow) m.marks
    -- The prompt is for the line after the last it read.
    ends sub m' = andThen (atPrompt (lineRead sub.unread)) (endBlock sub Nothing m')
    atPrompt left m' = second ((looseOutput m <> [MoveWatermark]) <>) (nextQueued c (Ready (PromptInfo c left mempty)) m')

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
continuationPrompt :: ChildId -> Place -> Model -> (Model, [Command])
continuationPrompt c at m = case m.child of
  Busy sub focus
    | sub.progress /= Sent -> (m, [])
    | inPrimary || (at == NotBelow && sub.endedBy /= AnyPrompt) -> (m, [MoveWatermark])
    | sub.unread > 1 -> let (sub', m') = echoed sub m in (m' & #child .~ Busy (sub' & #unread %~ lineRead) focus, [MoveWatermark])
    | otherwise -> uncurry asks (echoed sub m)
  -- A later line of an input of several, which was taken to have ended at
  -- the prompt after an earlier one. The lines after it are still counted, so
  -- that the last of them can be continued too (regression 128).
  Ready p
    | continues && p.unreadAtPrompt > 0 -> uncurry asks (uncurry echoed (laterLine p "" m))
    | otherwise -> (m, [MoveWatermark])
  Continuing sub
    | continues && sub.unread > 0 -> (m & #child .~ Continuing (sub & #unread %~ lineRead), [MoveWatermark])
    | otherwise -> (m, [MoveWatermark])
  Starting _ -> (m, [])
  Exited _ -> (m, [])
  where
    -- It follows a line, and is no part of a primary prompt.
    continues = not inPrimary && at /= NotBelow
    inPrimary = Frame.withinPrompt m.marks
    asks sub m' = second (MoveWatermark :) (nextQueued c (Continuing (sub & #unread %~ lineRead)) m')

-- | The child's output starts: it runs something. One taken to be at a prompt
-- is not: an input of several lines gets a prompt after each, and a later line
-- now runs, which C-c must reach (regression 116). Its command line is the
-- child's to say, or empty.
outputStarted :: ChildId -> Text -> Model -> (Model, [Command])
outputStarted c line m = case m.child of
  Ready p -> unasked (laterLine p line m)
  Busy sub focus -> case sub.progress of
    Sent -> runs sub focus m
    Running -> (m, [])
    Finished -> unasked (opened c line m)
  Continuing sub -> runs sub TypeAhead m
  Starting _ -> (m, [])
  Exited _ -> (m, [])
  where
    unasked (sub, m') = runs sub TypeAhead m'
    runs sub focus m' =
      let (sub', m'') = echoed sub m'
       in (m'' & #child .~ Busy (sub' & #progress .~ Running) focus, [MoveWatermark])

-- | What the child has written of a submission so far was the echo of its
-- input, and is dropped from its block.
echoed :: Submission -> Model -> (Submission, Model)
echoed sub m = (sub & #unshown .~ mempty, m & #store %~ Store.restart sub.block)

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
  Busy sub focus
    | sub.progress == Sent && at == NotBelow && sub.endedBy == NewPrompt -> (m, [])
    | otherwise -> ends sub focus m
  Continuing sub -> ends sub TypeAhead m
  Starting _ -> (m, [])
  Ready p
    | p.unreadAtPrompt > 0 -> let (sub, m') = laterLine p "" m in ends sub TypeAhead m'
    | otherwise -> (m, [])
  Exited _ -> (m, [])
  where
    ends sub focus m' = endBlock sub said m' & _1 % #child .~ Busy (sub & #progress .~ Finished) focus

-- | A submission's block ends here, if it has not already: its output is
-- captured, after what was held back of it is printed, and its status is what
-- the child said, or what the profile makes of the output.
endBlock :: Submission -> Maybe BlockStatus -> Model -> (Model, [Command])
endBlock sub said m = case sub.progress of
  Finished -> (m, [])
  Sent -> ends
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
-- back until it does, or the block ends.
--
-- A child that marks no prompt's end always seems to be drawing its prompt.
-- What scrolls away goes from the prompt's start on, so the prompt has gone
-- with it: something else is being written there, a background job's output,
-- say, and so is the rest of it, still on the screen (regression 152).
scrolled :: Piece -> Model -> (Model, [Command])
scrolled p m = case m.child of
  Starting _ -> loose
  -- It may be a later line's of an input of several, which gets its block only
  -- at the next mark (regression 148).
  Ready q
    | q.unreadAtPrompt > 0 && not promptText -> (pastPrompt & #child .~ Ready (q & #scrolledSince %~ (Seq.|> p)), [CommitOutput p])
    | otherwise -> loose
  Busy sub focus -> case sub.progress of
    Sent
      | Frame.marksOutput m.marks || Frame.awaitingPromptEnd m.marks -> (stored sub & #child .~ Busy (sub & #unshown %~ (Seq.|> p)) focus, [])
      | otherwise -> (stored sub, [CommitOutput p])
    Running -> (stored sub, [CommitOutput p])
    Finished -> loose
  Continuing _ -> (m, [])
  Exited _ -> (m, [])
  where
    promptText = Frame.drawingPrompt m.marks && not (Frame.omitsPromptEnd m.marks)
    pastPrompt = m & #marks %~ Frame.wentOn
    loose = if promptText then (m, []) else (pastPrompt, [CommitOutput p])
    stored sub = m & #store %~ Store.append sub.block p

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
  Exited _ -> Nothing

-- | The child is at a prompt, in this state: the oldest queued submission goes
-- out, or it waits for one.
nextQueued :: ChildId -> ChildState -> Model -> (Model, [Command])
nextQueued c prompt m = case Seq.viewl m.queued of
  Seq.EmptyL -> (m & #child .~ prompt, [])
  QueuedInput t shown Seq.:< rest -> sendInput c (submission prompt) t shown (m & #queued .~ rest)
  -- At a continuation prompt it ends the submission, so what comes after waits
  -- for the prompt that answers it, or would be taken for more of the same one
  -- (regression 133). It is one more thing for the child to read, as a line is.
  QueuedEnd Seq.:< rest
    | Just sub <- submission prompt,
      not (Seq.null rest),
      end@(_ : _) <- sendEnd m ->
        ( m
            & #queued .~ rest
            & #marks %~ Frame.abandoned
            & #child .~ Busy (sub & #unread %~ (+ 1) & #endedBy .~ AnyPrompt) TypeAhead,
          end
        )
    -- The child is still at its prompt until it reads this, and one that
    -- ignores it reads what comes after.
    | otherwise -> second (sendEnd m <>) (nextQueued c prompt (m & #queued .~ rest))

-- | Send an input to a child at a prompt, which is then busy with it: a new
-- block, or more of the submission that the child asked to continue.
-- Until M3.7's submission styles, an input is its lines on the terminal. More
-- of a submission is read after the lines of it still unread, so its own are
-- counted with those (regression 130). It is printed, as it is drawn, only
-- now, so that it is below the output of what ran before it (regression 142).
sendInput :: ChildId -> Maybe Submission -> Text -> Doc -> Model -> (Model, [Command])
sendInput c unfinished t shown m =
  ( m' & #child .~ Busy (sub & #unread %~ (+ lineCount) & #endedBy .~ (if T.null (T.strip t) then AnyPrimary else NewPrompt)) TypeAhead,
    [CommitDocs [shown], SendChild c (encodeUtf8 t <> "\n")]
  )
  where
    (sub, m') = case unfinished of
      Nothing -> opened c t m
      Just s -> (s, m & #store %~ Store.continue s.block t)
    lineCount = 1 + fromIntegral (T.count "\n" t)

-- | A submission of a new block with this input, of which the child has
-- nothing left to read.
opened :: ChildId -> Text -> Model -> (Submission, Model)
opened c t m =
  let (b, st) = Store.open t m.store
   in (Submission {childId = c, block = b, progress = Sent, unread = 0, endedBy = NewPrompt, unshown = mempty}, m & #store .~ st)

-- | The next of the lines the child had still to read at this prompt, which it
-- turns out to have gone on to: a submission of its own block, with this
-- input, what it has written that scrolled away, and those lines still to
-- read.
laterLine :: PromptInfo -> Text -> Model -> (Submission, Model)
laterLine p t m = (sub & #unread .~ p.unreadAtPrompt, m' & #store %~ \st -> foldl' (flip (Store.append sub.block)) st p.scrolledSince)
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
-- was before the step is what a submitted input is drawn from.
requests :: Time -> EditorState Void -> [Request Void] -> Model -> (Model, [Command])
requests _ _ [] m = (m, [])
requests t before (r : more) m = case r of
  WantCompletion rev b at -> also (AskCompletions rev b at)
  WantHint rev b -> also (AskHint rev b)
  WantHistory q -> also (AskHistory q)
  Record e -> also (Remember e)
  -- Until the tree behind the validator can be waited for (M4.15).
  WantValidity rev b ->
    let (s', rs') = Editor.step m.settings.plugins t (Answer (Validated rev (verdict m.settings.plugins rev b))) m.editor
     in requests t before (more <> rs') (m & #editor .~ s')
  Submit txt ->
    andThen next (submit txt (submitted m.settings.widthMode m.settings.plugins m.settings.theme before) m)
  EndInput -> andThen next (endInput m)
  Interrupt -> andThen next (interruptChild m)
  -- The application binds none of its own commands yet, so 'RunApp'
  -- carries 'Void' and cannot come.
  -- The external editor comes with M6.13.
  EditExternally _ _ -> next m
  where
    next = requests t before more
    also c = second (c :) (next m)

-- | A submitted input, and how it is drawn: sent if the child is at a prompt,
-- queued otherwise. What the child wrote at its prompt meanwhile is no part
-- of the input's block.
submit :: Text -> Doc -> Model -> (Model, [Command])
submit t shown m = case m.child of
  -- A child that does not mark its prompt's end has drawn it by now.
  Ready p -> second (looseOutput m <>) (sendInput p.childId Nothing t shown (m & #marks %~ Frame.wentOn))
  Continuing sub -> sendInput sub.childId (Just sub) t shown m
  Starting _ -> queue
  Busy _ _ -> queue
  Exited _ -> (m, [])
  where
    queue = (m & #queued %~ (Seq.|> QueuedInput t shown), [])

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
-- dropped, with the lines it has not read. So is one that asks for more of an
-- input, which gives the input up. At a primary prompt the editor has already
-- cleared the input.
interruptChild :: Model -> (Model, [Command])
interruptChild m = case m.child of
  Busy sub focus -> interrupted sub focus
  Continuing sub -> interrupted sub TypeAhead
  Starting (Started c) -> (m & #queued .~ mempty, [InterruptChild c])
  Starting Spawning -> (m & #queued .~ mempty, [])
  Ready _ -> (m, [])
  Exited _ -> (m, [])
  where
    interrupted sub focus =
      ( m & #queued .~ mempty & #marks %~ Frame.abandoned & #child .~ Busy (sub & #unread .~ 0 & #endedBy .~ AnyPrimary) focus,
        [InterruptChild sub.childId]
      )
