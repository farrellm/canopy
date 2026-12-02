{-# LANGUAGE StrictData #-}

-- | The editor (DESIGN.md §5.5, §5.8, D25): one pure function, 'step', from
-- an input and the editor's state to its next state and what it asks of the
-- application.
--
-- Everything the editor does is in 'step': the keymap and its prefixes,
-- the editing commands with their undo tree ("Tendril.Edit.Undo"), the
-- commands that are the editor's (accepting the input, history, structural
-- selection, the external editor, the application's own), dropping a stale
-- answer, and the hold after a 'NotReady'. The driver (@Tendril.Run@,
-- M2.14) and canopy each read the host and the clock, call 'step', and
-- answer its requests, so there is one editor, not two.
--
-- __Plug-ins__ are of two kinds. The fast ones are pure functions in
-- t'Plugins', passed to every 'step'. The slow ones are t'Request's, which
-- 'step' returns as data and the application answers later with an
-- t'Answer', an input like any other.
--
-- __Revisions.__ Every answer about the text names the t'Revision' it was
-- made for, and one for any revision but the current one is dropped, with a
-- comparison inside 'step': a late completion or hint never lands on a
-- buffer it was not made for. A revision is the edit state's @version@
-- (which moves with every change of the text), paired with a count of the
-- undo trees the editor has started (one for each input, each history entry
-- recalled, and each return to the input that history was recalled over),
-- so revisions only grow, and two states with one revision have one text.
--
-- __The hold.__ On 'AcceptOrNewline' the editor asks the validator. If it
-- says 'NotReady' (its state is behind the buffer, as canopy's syntax tree
-- is while a parse is out), the editor requests 'WantValidity' and holds
-- every later host input, in order, until 'Validated' arrives for that
-- revision; then it decides as the answer says, and replays what it held.
-- So typing straight after Enter is neither lost nor applied to the wrong
-- buffer, and a validator that never says 'NotReady' never holds anything.
-- C-c is not held: it ends the hold, drops what was held (Enter's submission
-- included) and interrupts, so an application that never answers cannot
-- freeze the editor; a 'Validated' after it is for an old revision.
module Tendril.Editor
  ( -- * Plug-ins
    Plugins (..),
    defaultPlugins,
    Span (..),
    Spans,
    Validity (..),
    Indent (..),
    Diag (..),
    bracketEnclosing,

    -- * Requests and answers
    Revision,
    Request (..),
    Answer (..),
    CompletionList (..),
    Candidate (..),
    Hint (..),
    HistoryQuery (..),
    HistoryEntry (..),
    historyPage,

    -- * The editor
    EditorState,
    editor,
    EditorInput (..),
    Time,
    millis,
    step,
  )
where

import Data.Char (isAsciiLower, isSpace)
import Data.Sequence qualified as Seq
import Data.Text qualified as T
import GHC.Records (HasField (..))
import Tendril.Edit.Command (Command (..), EditState, RegisterUse (..), editState, withBuffer)
import Tendril.Edit.Motion (Motion (..))
import Tendril.Edit.Register (Register (..))
import Tendril.Edit.Selection (Selection (..), region)
import Tendril.Edit.Undo (Time, Undoable, carrying, edit, interrupted, millis, reselect, undoable)
import Tendril.Keymap (Key (..), KeyChord, Keymap, Lookup (..), Mods (..), follow, key, withCtrl)
import Tendril.Render.Style (Style)
import Tendril.Term.Input (InputEvent (..), KeyAction (..), KeyEvent (..), keyText)
import Tendril.Text.Buffer (Buffer, BufferUnit (..), clusterEnd, clustersBefore, clustersFrom, fromText, isEmpty, lineEnd, lineStart)
import Tendril.Text.Units (Offset, Range, Unit (..), offset, range)

-- $setup
-- >>> import Tendril.Text.Units (offset, range)

-- * Plug-ins

-- | The fast plug-ins: pure functions of the text, which the editor calls
-- as it needs them. The application makes them for each 'step' from its
-- own state (canopy's close over the current input's syntax tree).
data Plugins = Plugins
  { -- | The text's styles, for the renderer (M2.12): spans of the text, in
    -- order and not overlapping, each drawn in its style over the input's.
    highlight :: Revision -> Buffer -> Spans,
    -- | Whether the text is a whole input, asked on 'AcceptOrNewline'.
    validate :: Revision -> Buffer -> Validity,
    -- | The range of the syntactic unit around a range, larger than it, if
    -- there is one: 'ExpandSelection' selects it.
    enclosing :: Buffer -> Range 'CodePoint -> Maybe (Range 'CodePoint)
  }

-- | No highlighting, every input complete, and brackets for structure
-- ('bracketEnclosing').
defaultPlugins :: Plugins
defaultPlugins =
  Plugins
    { highlight = \_ _ -> [],
      validate = \_ _ -> Complete,
      enclosing = bracketEnclosing
    }

-- | A range of the text drawn in a style.
data Span = Span
  { -- | the text
    over :: Range 'CodePoint,
    -- | its style
    style :: Style
  }
  deriving stock (Eq, Show)

-- | A text's styles, in order and not overlapping.
type Spans = [Span]

-- | What the validator says of a text.
data Validity
  = -- | It is a whole input: 'AcceptOrNewline' submits it.
    Complete
  | -- | It goes on: 'AcceptOrNewline' starts a new line, with this
    -- indentation.
    Incomplete Indent
  | -- | It can never be a whole input, for this reason: 'AcceptOrNewline'
    -- keeps it as it is, and the editor shows the reason until the text
    -- changes.
    Invalid Diag
  | -- | The validator's state is behind the text, so it cannot say yet: the
    -- editor asks for 'WantValidity' and holds the host's input until
    -- 'Validated' says.
    NotReady
  deriving stock (Eq, Show)

-- | The indentation a new line starts with.
newtype Indent = Indent Text
  deriving stock (Eq, Show)

-- | Why a text is invalid.
data Diag = Diag
  { -- | where, if the validator says
    at :: Maybe (Range 'CodePoint),
    -- | what to show
    message :: Text
  }
  deriving stock (Eq, Show)

-- | The innermost pair of brackets (@()@, @[]@ or @{}@) around a range, with
-- the brackets; 'Nothing' if none encloses it, or if a bracket on the way
-- out is closed by another kind. It reads only the text out to the pair, a
-- cluster at a time, so its cost is the distance to the brackets.
--
-- >>> bracketEnclosing "f(a, [b])" (range (offset 6) (offset 6))
-- Just (Range (Offset 5) (Offset 8))
-- >>> bracketEnclosing "f(a, [b])" (range (offset 5) (offset 8))
-- Just (Range (Offset 1) (Offset 9))
-- >>> bracketEnclosing "f(a, [b])" (range (offset 1) (offset 9))
-- Nothing
bracketEnclosing :: Buffer -> Range 'CodePoint -> Maybe (Range 'CodePoint)
bracketEnclosing b r = do
  (start, open) <- outward [] (clustersBefore b r.start)
  end <- onward open [] (clustersFrom b r.end)
  pure (range start end)
  where
    -- Back from the range's start: the closing brackets passed wait for
    -- their openers, and the first opener with none waiting is the pair's.
    outward waiting = \case
      [] -> Nothing
      (o, c) : cs -> case bracket c of
        Just (Closing k) -> outward (k : waiting) cs
        Just (Opening k) -> case waiting of
          [] -> Just (o, k)
          k' : rest
            | k == k' -> outward rest cs
            | otherwise -> Nothing
        Nothing -> outward waiting cs
    -- On from its end: the openers passed wait for their closers, and the
    -- first closer with none waiting must close the pair's opener.
    onward open waiting = \case
      [] -> Nothing
      c@(_, t) : cs -> case bracket t of
        Just (Opening k) -> onward open (k : waiting) cs
        Just (Closing k) -> case waiting of
          []
            | k == open -> Just (clusterEnd c)
            | otherwise -> Nothing
          k' : rest
            | k == k' -> onward open rest cs
            | otherwise -> Nothing
        Nothing -> onward open waiting cs
    bracket t = case T.uncons t of
      Just ('(', _) -> Just (Opening Round)
      Just ('[', _) -> Just (Opening Square)
      Just ('{', _) -> Just (Opening Curly)
      Just (')', _) -> Just (Closing Round)
      Just (']', _) -> Just (Closing Square)
      Just ('}', _) -> Just (Closing Curly)
      _ -> Nothing

-- | A bracket, and which way it faces.
data Bracket = Opening BracketKind | Closing BracketKind

-- | A kind of bracket.
data BracketKind = Round | Square | Curly
  deriving stock (Eq)

-- * Requests and answers

-- | Which text an answer was made for: it only grows, and two states with
-- one revision have one text. Read the editor's as @s.revision@.
data Revision = Revision Word Word
  deriving stock (Eq, Ord, Show)

-- | What the editor asks of the application.
data Request app
  = -- | Completions for the text at the cursor, answered by 'Completed'.
    -- The completion menu (M2.12) asks for them.
    WantCompletion Revision Buffer (Offset 'CodePoint)
  | -- | A hint for the text at the cursor, answered by 'Hinted'. Asked
    -- whenever the text changes, unless it is empty.
    WantHint Revision Buffer (Offset 'CodePoint)
  | -- | The validity of a text the validator was 'NotReady' for, answered
    -- by 'Validated'. The editor holds the host's input until it comes.
    WantValidity Revision Buffer
  | -- | Earlier inputs, answered by 'Recalled'.
    WantHistory HistoryQuery
  | -- | Keep an input in the history.
    Record HistoryEntry
  | -- | The input is complete: here it is. The editor goes on with an empty
    -- one.
    Submit Text
  | -- | The user ended input (C-d on an empty input).
    EndInput
  | -- | The user interrupted (C-c). The editor goes on with an empty input.
    Interrupt
  | -- | Run one of the application's own commands.
    RunApp app
  | -- | Edit the text in an external editor, answered by 'Edited'.
    EditExternally Revision Buffer
  deriving stock (Eq, Show)

-- | The application's answer to a request.
data Answer
  = -- | Completions for a revision ('WantCompletion').
    Completed Revision CompletionList
  | -- | A hint for a revision, if there is one ('WantHint').
    Hinted Revision (Maybe Hint)
  | -- | A revision's validity ('WantValidity').
    Validated Revision Validity
  | -- | The entries a query asked for, newest first: fewer than its limit
    -- when there are no more ('WantHistory').
    Recalled HistoryQuery [HistoryEntry]
  | -- | The text the external editor left, for the revision it was given
    -- ('EditExternally'): it replaces the input, as one step to undo.
    Edited Revision Text
  deriving stock (Eq, Show)

-- | Completions: a range of the text, and what may replace it.
data CompletionList = CompletionList
  { -- | what a candidate replaces
    replacing :: Range 'CodePoint,
    -- | the candidates, best first
    candidates :: [Candidate]
  }
  deriving stock (Eq, Show)

-- | One completion.
data Candidate = Candidate
  { -- | the text it inserts
    insert :: Text,
    -- | what to show beside it (a type, a kind), if anything
    detail :: Maybe Text
  }
  deriving stock (Eq, Show)

-- | Text to show after the cursor, greyed, as a suggestion.
newtype Hint = Hint Text
  deriving stock (Eq, Show)

-- | A query for earlier inputs: the newest entries after skipping some,
-- for the history browsing that started at a revision.
data HistoryQuery = HistoryQuery
  { -- | the revision the browsing started at, which names it: an answer
    -- for browsing that has ended is dropped
    from :: Revision,
    -- | how many of the newest entries to pass over
    skip :: Word,
    -- | the most entries to return
    limit :: Word
  }
  deriving stock (Eq, Show)

-- | An input kept in the history.
newtype HistoryEntry = HistoryEntry Text
  deriving stock (Eq, Show)

-- | How many entries the editor asks for at a time: 64.
historyPage :: Word
historyPage = 64

-- * The editor

-- | One input to 'step'.
data EditorInput
  = -- | What the host sent ("Tendril.Term.Input").
    Host InputEvent
  | -- | An answer to one of the editor's requests.
    Answer Answer
  deriving stock (Eq, Show)

-- | The editor's state: the input being edited, with its undo tree, and
-- everything the editor keeps between inputs. Read
--
-- * @s.state@, the t'EditState' (the text, cursor, selection, kill ring and
--   registers), and @s.undo@, it with its tree;
-- * @s.revision@, the t'Revision' an answer must name;
-- * @s.hint@, @s.completions@ and @s.diagnostic@, the answers and the
--   validator's reason for the current revision, cleared when the text
--   changes;
-- * @s.holding@, whether host input is held for a 'Validated';
-- * @s.pending@, whether a key sequence is part way through (a keymap
--   prefix, or a command waiting for its argument key).
data EditorState app = EditorState
  { edUndo :: Undoable,
    -- | Counts the undo trees started, the revision's first part.
    edTrees :: Word,
    edKeys :: Keys app,
    edAwait :: Maybe Await,
    edHold :: Maybe Hold,
    edBrowse :: Maybe Browse,
    -- | The selections each 'ExpandSelection' replaced, newest first, for
    -- 'ShrinkSelection' to put back.
    edExpanded :: [Selection],
    edHint :: Maybe Hint,
    edCompletions :: Maybe CompletionList,
    edDiagnostic :: Maybe Diag
  }

-- | The keymap, and the part of it a prefix has reached.
data Keys app = forall m. Keys (Keymap app m) (Maybe (Keymap app m))

-- | A command waiting for its argument key.
data Await = Quoted | NameRegister RegisterUse

-- | Host input held after a 'NotReady', and the revision it waits for.
data Hold = Hold Revision (Seq (Time, InputEvent))

-- | History being browsed: the input it started over, the entries recalled
-- so far (newest first), which one is shown (0 for the input), and the
-- query out, if any.
data Browse = Browse
  { draft :: Undoable,
    origin :: Revision,
    entries :: Seq Text,
    shown :: Int,
    -- | No entries are older than these.
    exhausted :: Bool,
    -- | The query out, and how many entries back to go when it is answered.
    asked :: Maybe (HistoryQuery, Int)
  }

instance HasField "state" (EditorState app) EditState where
  getField s = s.edUndo.state

instance HasField "undo" (EditorState app) Undoable where
  getField = (.edUndo)

instance HasField "revision" (EditorState app) Revision where
  getField s = Revision s.edTrees s.edUndo.state.version

instance HasField "hint" (EditorState app) (Maybe Hint) where
  getField = (.edHint)

instance HasField "completions" (EditorState app) (Maybe CompletionList) where
  getField = (.edCompletions)

instance HasField "diagnostic" (EditorState app) (Maybe Diag) where
  getField = (.edDiagnostic)

instance HasField "holding" (EditorState app) Bool where
  getField = isJust . (.edHold)

instance HasField "pending" (EditorState app) Bool where
  getField s = isJust s.edAwait || case s.edKeys of Keys _ p -> isJust p

-- | An editor with an empty input, reading keys through a keymap.
editor :: Keymap app m -> EditorState app
editor km =
  EditorState
    { edUndo = undoable (editState mempty),
      edTrees = 0,
      edKeys = Keys km Nothing,
      edAwait = Nothing,
      edHold = Nothing,
      edBrowse = Nothing,
      edExpanded = [],
      edHint = Nothing,
      edCompletions = Nothing,
      edDiagnostic = Nothing
    }

-- | The editor after one input, at a time, and what it asks of the
-- application, in order. The time is when the input arrived, in
-- milliseconds from any origin that stays put, for undo's coalescing
-- ("Tendril.Edit.Undo"); the editor has no clock.
--
-- A key is looked up in the keymap: a bound command runs, a prefix waits
-- for the next key, and a key bound to nothing with no prefix pending types
-- its text, if it has any ('keyText'). A key sequence bound to nothing is
-- dropped. Besides the commands, the editor has these keys of its own:
--
-- * C-c interrupts: 'Interrupt', and an empty input. It is never held: in a
--   hold, it ends the hold and drops what was held.
-- * C-d on an empty input ends it ('EndInput'), where it is bound to
--   @'Delete' 'NextCluster'@ (as in the Emacs keymap).
-- * A @'Move' 'LineUp'@ on the first line recalls the previous history
--   entry, and a @'Move' 'LineDown'@ on the last the next, since they would
--   not move.
--
-- A paste is inserted with its line breaks made line feeds. A key release,
-- a mouse report, focus, a resize, a reply and an unknown sequence do
-- nothing here; the driver handles what it needs of them.
step :: Plugins -> Time -> EditorInput -> EditorState app -> (EditorState app, [Request app])
step p t input s = case input of
  Host e -> case s.edHold of
    Just (Hold r held)
      | interrupts e -> (fresh s, [Interrupt])
      | otherwise -> (s {edHold = Just (Hold r (held Seq.|> (t, e)))}, [])
    Nothing -> host p t e s
  Answer a -> answer p t a s

-- | Whether a host input is C-c pressed, which interrupts.
interrupts :: InputEvent -> Bool
interrupts = \case
  Key k -> k.action /= Release && k.chord == control 'c'
  _ -> False

-- | A host input, with nothing held.
host :: Plugins -> Time -> InputEvent -> EditorState app -> (EditorState app, [Request app])
host p t e s = case e of
  Key k -> onKey p t k s
  Paste txt -> command p t Nothing (Insert (lineFeeds txt)) (resetKeys s)
  Mouse _ -> (s, [])
  Focus _ -> (s, [])
  Resize _ -> (s, [])
  Reply _ -> (s, [])
  Unknown _ -> (s, [])
  where
    lineFeeds = T.map (\ch -> if ch == '\r' then '\n' else ch) . T.replace "\r\n" "\n"

-- | A key event.
onKey :: Plugins -> Time -> KeyEvent -> EditorState app -> (EditorState app, [Request app])
onKey p t e s
  | e.action == Release = (s, [])
  -- A modifier pressed on its own (kitty's report-all-keys) is part of the
  -- next chord, so it neither ends a prefix nor answers a pending argument.
  | Modifier _ <- e.chord.key = (s, [])
  | Just a <- s.edAwait = argument a
  | interrupts (Key e) = (fresh s, [Interrupt])
  | otherwise = case s.edKeys of
      Keys km at -> case follow e.chord (fromMaybe km at) of
        Bound cmd -> command p t (Just e.chord) cmd (resetKeys s)
        Prefix km' -> (s {edKeys = Keys km (Just km')}, [])
        Unbound
          | isJust at -> (resetKeys s, [])
          | otherwise -> maybe (s, []) (\txt -> command p t Nothing (Insert txt) s) (keyText e)
  where
    done = s {edAwait = Nothing}
    argument = \case
      Quoted -> maybe (editorCommand done, []) (\c -> command p t Nothing (Insert (T.singleton c)) done) (quoted e)
      NameRegister use -> case T.unpack <$> keyText e of
        Just [c] ->
          command p t Nothing (registerCommand use (Register c)) done
        _ -> (editorCommand done, [])

-- | What a register named for 'AskRegister' is used for.
registerCommand :: RegisterUse -> Register -> Command app m
registerCommand = \case
  StoreInRegister -> CopyToRegister
  InsertFromRegister -> InsertRegister

-- | The character a quoted insert inserts for a key: the one it types
-- ('keyText', so a shifted symbol too), or the control character it stands
-- for (C-j a line feed, Tab a tab).
quoted :: KeyEvent -> Maybe Char
quoted e
  | c.mods.alt || c.mods.super = Nothing
  | c.mods.ctrl = case c.key of
      Char ch
        | ch == ' ' || ch == '@' -> Just '\NUL'
        | ch == '?' -> Just '\DEL'
        | isAsciiLower ch -> Just (chr (ord ch - 0x60))
        | ch >= 'A' && ch <= '_' -> Just (chr (ord ch - 0x40))
      _ -> Nothing
  | Just (ch, _) <- T.uncons =<< keyText e = Just ch
  | c.mods.shift = Nothing
  | otherwise = case c.key of
      Tab -> Just '\t'
      Enter -> Just '\r'
      Escape -> Just '\ESC'
      Backspace -> Just '\DEL'
      _ -> Nothing
  where
    c = e.chord

-- | A command, from a chord if a key ran it.
command :: Plugins -> Time -> Maybe KeyChord -> Command app m -> EditorState app -> (EditorState app, [Request app])
command p t ch cmd s0 = settle s0 $ case cmd of
  Move LineUp | lineStart buffer x == offset 0 -> history Older s0
  Move LineDown | lineEnd buffer x == extent buffer -> history Newer s0
  HistoryPrev -> history Older s0
  HistoryNext -> history Newer s0
  _ -> edited (other cmd)
  where
    -- Browsing ends when the text is changed by anything but the history,
    -- so a motion in a recalled entry, and C-p from its first line, go on
    -- browsing.
    edited (s', rs) = (if s'.revision /= s0.revision then s' {edBrowse = Nothing} else s', rs)
    other = \case
      Delete NextCluster | ch == Just (control 'd') && isEmpty buffer -> (s, [EndInput])
      AcceptOrNewline -> decide t (p.validate s0.revision buffer) s
      ExpandSelection -> expand
      ShrinkSelection -> case s0.edExpanded of
        sel : rest -> (s {edUndo = reselect sel s.edUndo, edExpanded = rest}, [])
        [] -> (editorCommand s, [])
      EditExternal -> (editorCommand s, [EditExternally s0.revision buffer])
      App a -> (editorCommand s, [RunApp a])
      QuotedInsert -> (editorCommand s {edAwait = Just Quoted}, [])
      AskRegister use -> (editorCommand s {edAwait = Just (NameRegister use)}, [])
      c -> (editWith t c s, [])
    -- Any command but structural selection forgets the selections it
    -- replaced.
    s = s0 {edExpanded = []}
    buffer = s0.state.buffer
    x = s0.state.cursor
    expand =
      let sel = s0.state.selection
          r = fromMaybe (range sel.cursor sel.cursor) (region sel)
       in case p.enclosing buffer r of
            Just r'
              | r' /= r && r'.start <= r.start && r.end <= r'.end ->
                  (s {edUndo = reselect (Selection r'.end (Just r'.start)) s.edUndo, edExpanded = sel : s0.edExpanded}, [])
            _ -> (editorCommand s0, [])

-- | An editing command, run on the undo tree; one that is the editor's is
-- only an interruption ('command' handles each before this).
editWith :: Time -> Command app m -> EditorState app -> EditorState app
editWith t cmd s = maybe (editorCommand s) (\u -> s {edUndo = u}) (edit t cmd s.edUndo)

-- | What any of the editor's own commands leaves: a run of kills, a yank's
-- claim and a run of typing end.
editorCommand :: EditorState app -> EditorState app
editorCommand s = s {edUndo = interrupted s.edUndo}

-- | What 'AcceptOrNewline' does, as the validator says.
decide :: Time -> Validity -> EditorState app -> (EditorState app, [Request app])
decide t v s = case v of
  Complete ->
    let txt = toText s.state.buffer
     in (fresh s, [Record (HistoryEntry txt) | not (T.all isSpace txt)] <> [Submit txt])
  Incomplete (Indent i) -> (editWith t (Insert ("\n" <> i)) s, [])
  Invalid d -> (editorCommand s {edDiagnostic = Just d}, [])
  NotReady -> (s {edHold = Just (Hold s.revision Seq.empty)}, [WantValidity s.revision s.state.buffer])

-- | An answer.
answer :: Plugins -> Time -> Answer -> EditorState app -> (EditorState app, [Request app])
answer p t a s = case a of
  Completed r cs -> (if current r then s {edCompletions = Just cs} else s, [])
  Hinted r h -> (if current r then s {edHint = h} else s, [])
  Edited r txt
    | current r -> command p t Nothing (ReplaceAll txt) (resetKeys s)
    | otherwise -> (s, [])
  Validated r v -> case s.edHold of
    Just (Hold r' held)
      | r == r' ->
          -- An answer during the hold ('Edited', 'Recalled') may have
          -- changed the text since: then this validity is not its, and the
          -- validator is asked again about the text there is now.
          let v' = if current r then v else p.validate s.revision s.state.buffer
              (s', rs) = settle s (decide t v' s {edHold = Nothing})
           in foldl' replay (s', rs) held
    _ -> (s, [])
  Recalled q es -> case s.edBrowse of
    Just b
      | Just (q', n) <- b.asked,
        q == q' ->
          let b' =
                b
                  { entries = b.entries <> Seq.fromList [e | HistoryEntry e <- es],
                    exhausted = fromIntegral (length es) < q.limit,
                    asked = Nothing
                  }
           in settle s (browse n b' s)
    _ -> (s, [])
  where
    current r = r == s.revision
    replay (s', rs) (t', e) = second (rs <>) (step p t' (Host e) s')

-- | Which way through the history.
data Direction = Older | Newer

-- | A history command: browsing starts over the current input, if it has
-- not, and moves one entry.
history :: Direction -> EditorState app -> (EditorState app, [Request app])
history dir s = browse (case dir of Older -> 1; Newer -> -1) b s
  where
    b =
      fromMaybe
        (Browse {draft = s.edUndo, origin = s.revision, entries = Seq.empty, shown = 0, exhausted = False, asked = Nothing})
        s.edBrowse

-- | Move @n@ entries back (or on, if negative) through the history, as far
-- as there are entries, and ask for more if they run out; a move that is
-- owed waits for the answer.
browse :: Int -> Browse -> EditorState app -> (EditorState app, [Request app])
browse n b s
  | target > loaded && not b.exhausted =
      let waiting q = show' loaded (Just (q, target - loaded))
       in case b.asked of
            Just (q, _) -> (waiting q, [])
            Nothing ->
              let q = HistoryQuery {from = b.origin, skip = fromIntegral loaded, limit = historyPage}
               in (waiting q, [WantHistory q])
  | otherwise = (show' (max 0 (min loaded target)) (second (const 0) <$> b.asked), [])
  where
    loaded = Seq.length b.entries
    -- Where the moves owed, and this one, lead.
    target = b.shown + n + maybe 0 snd b.asked
    -- Entry @i@ shown, with a query out as @q@ says.
    show' i q = case tree i of
      Just s' -> s' {edBrowse = Just b {shown = i, asked = q}}
      Nothing -> s {edBrowse = Just b {asked = q}}
    tree i
      | i == b.shown = Just s {edUndo = interrupted s.edUndo}
      | i == 0 = Just (newTree (interrupted b.draft) s)
      | otherwise = (\e -> newTree (undoable (withBuffer (fromText e) s.state)) s) <$> Seq.lookup (i - 1) b.entries

-- | The editor with another undo tree in place of its own: the revision
-- moves on to the next count of trees, and the kill ring and registers
-- carry over, since they belong to the editor, not to one input.
newTree :: Undoable -> EditorState app -> EditorState app
newTree u s = s {edUndo = carrying s.state u, edTrees = s.edTrees + 1, edExpanded = []}

-- | The editor with an empty input, as after a submission or an
-- interruption: the kill ring and the registers stay.
fresh :: EditorState app -> EditorState app
fresh s =
  clearAnswers (newTree (undoable (withBuffer mempty s.state)) (resetKeys s)) {edHold = Nothing, edBrowse = Nothing}

-- | The keymap back at its start, with no argument awaited.
resetKeys :: EditorState app -> EditorState app
resetKeys s = s {edKeys = case s.edKeys of Keys km _ -> Keys km Nothing, edAwait = Nothing}

-- | After a command: if the text changed, the answers about the old one go,
-- and a hint is asked for the new one.
settle :: EditorState app -> (EditorState app, [Request app]) -> (EditorState app, [Request app])
settle s0 (s, rs)
  | s.revision == s0.revision = (s, rs)
  | otherwise =
      ( clearAnswers s,
        rs <> [WantHint s.revision s.state.buffer s.state.cursor | not (isEmpty s.state.buffer)]
      )

-- | The editor without the answers and the reason about its text.
clearAnswers :: EditorState app -> EditorState app
clearAnswers s = s {edHint = Nothing, edCompletions = Nothing, edDiagnostic = Nothing}

-- | A letter with ctrl.
control :: Char -> KeyChord
control = withCtrl . key . Char
