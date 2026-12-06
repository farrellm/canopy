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
-- every later input that could change the text (host input, and the
-- 'Edited' and 'Recalled' answers), in order, until 'Validated' arrives for
-- that revision; then it decides as the answer says, and replays what it
-- held. So the text Enter decides on is the text it was pressed on, typing
-- straight after Enter is neither lost nor applied to the wrong buffer, and
-- a validator that never says 'NotReady' never holds anything.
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
    Menu,
    Search,
    EditorInput (..),
    Time,
    millis,
    step,
  )
where

import Data.Char (isSpace)
import Data.Sequence qualified as Seq
import Data.Text qualified as T
import GHC.Records (HasField (..))
import Tendril.Edit.Command (Command (..), EditState, MenuId (..), RegisterUse (..), SearchKind (..), editState, setSelection, withBuffer)
import Tendril.Edit.Motion (Motion (..), onFirstLine, onLastLine)
import Tendril.Edit.Register (Register (..))
import Tendril.Edit.Selection (Selection (..), collapsed, region)
import Tendril.Edit.Undo (Time, Undoable, carrying, edit, interrupted, millis, reselect, undoable)
import Tendril.Keymap (Key (..), KeyChord, Keymap, Lookup (..), controlChar, follow, key, withCtrl, withShift)
import Tendril.Render.Style (Style)
import Tendril.Term.Input (InputEvent (..), KeyAction (..), KeyEvent (..), keyText)
import Tendril.Text.Buffer (Buffer, clusterEnd, clustersBefore, clustersFrom, extent, fromText, isEmpty)
import Tendril.Text.Units (Offset, Range, Unit (..), range)
import Tendril.Widget.Hint (Hint (..), firstWord)
import Tendril.Widget.Menu (Candidate (..), CompletionList (..), Menu, menu, next, previous, selected)
import Tendril.Widget.Search (Search, addMatches, deleteBack, newer, older, search, showing, typeText, wants)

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
  | -- | A hint for the text: what may follow its end, wherever the cursor
    -- is, as fish suggests for the whole command line. Answered by
    -- 'Hinted', and asked whenever the text changes, unless it is empty.
    -- It names no cursor: the answer is kept while the cursor moves, so it
    -- must not depend on where the cursor was.
    WantHint Revision Buffer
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
    -- ('EditExternally'): it replaces the input, as one step to undo, with
    -- its line breaks made line feeds.
    Edited Revision Text
  deriving stock (Eq, Show)

-- | A query for earlier inputs: the newest entries that contain a text,
-- after skipping some, for the history browsing or search that started at a
-- revision.
data HistoryQuery = HistoryQuery
  { -- | the revision the browsing or search started at, which names it: an
    -- answer for one that has ended is dropped
    from :: Revision,
    -- | the text an entry must contain: empty to browse every entry, or
    -- what a history search is for (M2.12)
    matching :: Text,
    -- | how many of the newest entries that contain it to pass over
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
-- * @s.menu@, the completion menu, if it is open, and @s.search@, the
--   history search, if one is under way (M2.12);
-- * @s.holding@, whether input is held for a 'Validated';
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
    edDiagnostic :: Maybe Diag,
    edMenu :: Maybe MenuState,
    edSearch :: Maybe Searching
  }

-- | The completion menu: asked for, its completions not here yet, or open.
data MenuState = MenuWanted | MenuOpen Menu

-- | A history search under way: the widget, the revision it started at,
-- the query out, if any, and the input kept back until it is answered.
data Searching = Searching
  { widget :: Search,
    since :: Revision,
    query :: Maybe HistoryQuery,
    -- | A key that would take the match, pressed with none shown while the
    -- history is asked for one, and the host input after it, in order.
    deferred :: Seq (Time, EditorInput)
  }

-- | The keymap, and the part of it a prefix has reached.
data Keys app = forall m. Keys (Keymap app m) (Maybe (Keymap app m))

-- | A command waiting for its argument key.
data Await = Quoted | NameRegister RegisterUse

-- | Input held after a 'NotReady', and the revision it waits for.
data Hold = Hold Revision (Seq (Time, EditorInput))

-- | History being browsed: the input it started over, the entries recalled
-- so far (newest first), which one is shown (0 for the input), and the
-- query out, if any.
data Browse = Browse
  { draft :: Undoable,
    origin :: Revision,
    entries :: Seq Text,
    -- | How many of the entries, at the front, are a search's match and
    -- not the history's pages, which are fetched as if they were not there.
    searched :: Int,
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

instance HasField "menu" (EditorState app) (Maybe Menu) where
  getField s = case s.edMenu of
    Just (MenuOpen m) -> Just m
    _ -> Nothing

instance HasField "search" (EditorState app) (Maybe Search) where
  getField s = (.widget) <$> s.edSearch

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
      edDiagnostic = Nothing,
      edMenu = Nothing,
      edSearch = Nothing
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
-- * A @'Move' 'LineUp'@ on the first line recalls the previous history
--   entry, and a @'Move' 'LineDown'@ on the last the next, since they would
--   not move.
--
-- A paste is inserted with its line breaks made line feeds. A key release,
-- a mouse report, focus, a resize, a reply and an unknown sequence do
-- nothing here; the driver handles what it needs of them.
step :: Plugins -> Time -> EditorInput -> EditorState app -> (EditorState app, [Request app])
step p t input s = case s.edHold of
  Just (Hold r held)
    | Host e <- input, interrupts e -> (fresh s, [Interrupt])
    | held' input -> (s {edHold = Just (Hold r (held Seq.|> (t, input)))}, [])
  _ -> case input of
    Host e -> host p t e s
    Answer a -> answer p t a s
  where
    -- What a hold keeps back: anything that could change the text.
    held' = \case
      Host _ -> True
      Answer (Edited {}) -> True
      Answer (Recalled {}) -> True
      Answer _ -> False

-- | Whether a host input is C-c pressed, which interrupts.
interrupts :: InputEvent -> Bool
interrupts = \case
  Key k -> k.action /= Release && k.chord == control 'c'
  _ -> False

-- | A host input, with nothing held.
host :: Plugins -> Time -> InputEvent -> EditorState app -> (EditorState app, [Request app])
host p t e s = case e of
  _
    | Just se <- s.edSearch,
      not (Seq.null se.deferred),
      not (interrupts e) ->
        (s {edSearch = Just se {deferred = se.deferred Seq.|> (t, Host e)}}, [])
  Key k -> onKey p t k s
  Paste txt
    | Just se <- s.edSearch -> searchWith (typeText (lineFeeds txt)) se s
    | otherwise -> command p t (Insert (lineFeeds txt)) (resetKeys s)
  Mouse _ -> (s, [])
  Focus _ -> (s, [])
  Resize _ -> (s, [])
  Reply _ -> (s, [])
  Unknown _ -> (s, [])

-- | A text with its line breaks made line feeds.
lineFeeds :: Text -> Text
lineFeeds = T.map (\ch -> if ch == '\r' then '\n' else ch) . T.replace "\r\n" "\n"

-- | A key event.
onKey :: Plugins -> Time -> KeyEvent -> EditorState app -> (EditorState app, [Request app])
onKey p t e s
  | e.action == Release = (s, [])
  -- A modifier pressed on its own (kitty's report-all-keys) is part of the
  -- next chord, so it neither ends a prefix nor answers a pending argument.
  | Modifier _ <- e.chord.key = (s, [])
  -- C-q quotes even C-c; any other key reading its argument is interrupted.
  | Just Quoted <- s.edAwait = argument Quoted
  | interrupts (Key e) = (fresh s, [Interrupt])
  | Just a <- s.edAwait = argument a
  | Just se <- s.edSearch = searchKey p t e se s
  | Just (MenuOpen mn) <- s.edMenu = menuKey p t e mn s
  | otherwise = case s.edKeys of
      Keys km at -> case follow e.chord (fromMaybe km at) of
        Bound cmd -> command p t cmd (resetKeys s)
        -- A prefix gives up a menu waiting for its completions, as a command
        -- would, so they cannot open it, or put a candidate in, part way
        -- through a key sequence. No menu is open here ('menuKey').
        Prefix km' -> (s {edKeys = Keys km (Just km'), edMenu = Nothing}, [])
        Unbound
          | isJust at -> (resetKeys s, [])
          | otherwise -> maybe (s, []) (\txt -> command p t (Insert txt) s) (keyText e)
  where
    done = s {edAwait = Nothing}
    argument = \case
      Quoted -> maybe (editorCommand done, []) (\txt -> command p t (Insert txt) done) (quoted e)
      NameRegister use -> case T.unpack <$> keyText e of
        Just [c] ->
          command p t (registerCommand use (Register c)) done
        _ -> (editorCommand done, [])

-- | What a key does in a widget: read from the command it is bound to at
-- the keymap's root, so a widget follows the keymap the editor reads, and
-- from Escape and Shift-Tab, which no keymap binds.
data WidgetKey
  = -- | 'OpenMenu', or a line down: the menu's next candidate.
    NextItem
  | -- | A line up, or Shift-Tab: the menu's candidate before.
    PrevItem
  | -- | 'AcceptOrNewline': take the candidate or the match.
    Take
  | -- | 'Deselect' (Emacs's C-g), or Escape: leave the widget.
    Leave
  | -- | 'HistorySearch': the next match that way.
    SearchOn SearchKind
  | -- | @'Delete' 'PrevCluster'@: the search's text one cluster shorter.
    DeleteBack

-- | The widget key a chord is, if any.
widgetKey :: KeyChord -> EditorState app -> Maybe WidgetKey
widgetKey ch s
  | ch == key Escape = Just Leave
  | ch == withShift (key Tab) = Just PrevItem
  | otherwise = case s.edKeys of
      Keys km _ -> case follow ch km of
        Bound cmd -> case cmd of
          OpenMenu _ -> Just NextItem
          Move LineDown -> Just NextItem
          Move LineUp -> Just PrevItem
          AcceptOrNewline -> Just Take
          Deselect -> Just Leave
          HistorySearch k -> Just (SearchOn k)
          Delete PrevCluster -> Just DeleteBack
          _ -> Nothing
        _ -> Nothing

-- | A key while the history search is under way. Typing searches for more,
-- its keys move between matches, Enter takes the match into the input and
-- C-g or Escape leaves the input as it was; any other key takes the match
-- and then does what it does. With no match shown while the history is
-- asked for the text's first, a key that would take one waits, with the
-- input after it, for the answer (C-c does not wait).
searchKey :: Plugins -> Time -> KeyEvent -> Searching -> EditorState app -> (EditorState app, [Request app])
searchKey p t e se s = case widgetKey e.chord s of
  Just (SearchOn k) -> searchWith (searchMove k) se s
  Just DeleteBack -> searchWith deleteBack se s
  Just Take
    | waiting -> deferKey
    | otherwise -> takeMatch se s
  Just Leave -> (editorCommand s {edSearch = Nothing}, [])
  _ -> case keyText e of
    Just txt -> searchWith (typeText txt) se s
    Nothing
      | waiting -> deferKey
      | otherwise ->
          let (s', rs) = takeMatch se s
           in second (rs <>) (onKey p t e s')
  where
    -- No match shown, and the history asked for the text's first: a key
    -- that takes the match waits for the answer, rather than take nothing.
    waiting = isNothing (showing se.widget) && isJust (wants se.widget)
    deferKey = (s {edSearch = Just se {deferred = Seq.singleton (t, Host (Key e))}}, [])

-- | The search's move to its next match the way a 'HistorySearch' goes.
searchMove :: SearchKind -> Search -> Search
searchMove = \case
  SearchBackward -> older
  SearchForward -> newer

-- | The search after a change to it, asking the history for more matches
-- if a move waits for them.
searchWith :: (Search -> Search) -> Searching -> EditorState app -> (EditorState app, [Request app])
searchWith f se s = case wants w of
  Just k
    | let q = HistoryQuery {from = se.since, matching = w.needle, skip = k, limit = historyPage},
      Just q /= se.query ->
        (s {edSearch = Just se {widget = w, query = Just q}}, [WantHistory q])
  _ -> (s {edSearch = Just se {widget = w}}, [])
  where
    w = f se.widget

-- | The search ended, its match shown put into the input with the cursor
-- where the text searched for starts, as a history entry is: an undo tree
-- of its own, browsed as one, so moving on past it puts back the input as
-- it was before the search, and moving back goes on to the newest entry.
-- With no match shown, the input is as it was.
takeMatch :: Searching -> EditorState app -> (EditorState app, [Request app])
takeMatch se s0 = case showing se.widget of
  Nothing -> (editorCommand s, [])
  Just (m, at) ->
    settle s (entryTree m (Just at) s {edBrowse = Just (taken m)}, [])
  where
    s = s0 {edSearch = Nothing}
    -- Browsing over the input the search started from, or over the one
    -- that browsing already started from.
    taken m =
      let (d, o) = case s.edBrowse of
            Just b | b.shown /= 0 -> (b.draft, b.origin)
            _ -> (s.edUndo, se.since)
       in Browse {draft = d, origin = o, entries = Seq.singleton m, searched = 1, shown = 1, exhausted = False, asked = Nothing}

-- | A key while the completion menu is open. Its keys move between
-- candidates, Enter puts the chosen one in, and C-g or Escape closes it;
-- any other key closes it and then does what it does.
menuKey :: Plugins -> Time -> KeyEvent -> Menu -> EditorState app -> (EditorState app, [Request app])
menuKey p t e mn s = case widgetKey e.chord s of
  Just NextItem -> (s {edMenu = Just (MenuOpen (next mn))}, [])
  Just PrevItem -> (s {edMenu = Just (MenuOpen (previous mn))}, [])
  Just Take -> command p t (candidateCommand mn.replacing (selected mn)) closed
  Just Leave -> (editorCommand closed, [])
  _ -> onKey p t e closed
  where
    closed = s {edMenu = Nothing}

-- | The command that puts a candidate in place of the range it replaces.
candidateCommand :: Range 'CodePoint -> Candidate -> Command app m
candidateCommand r c = ReplaceRange r c.insert

-- | Whether completions are for the text at a cursor: it is in the range
-- they replace, or at one of its ends. Completions are kept for a revision,
-- and a motion keeps the revision, so ones asked for elsewhere are not
-- opened here.
covers :: CompletionList -> Offset 'CodePoint -> Bool
covers cs x = cs.replacing.start <= x && x <= cs.replacing.end

-- | Completions for the menu: it opens on them, or, with one candidate, is
-- closed and the command that puts it in is given back to run, unless a
-- hold is waiting, when nothing may change the text. With none, it does not
-- open.
openMenu :: CompletionList -> EditorState app -> Either (Command app m, EditorState app) (EditorState app)
openMenu cs s = case menu cs of
  Just mn
    | [c] <- cs.candidates, not s.holding -> Left (candidateCommand cs.replacing c, s {edMenu = Nothing})
    | otherwise -> Right s {edMenu = Just (MenuOpen mn)}
  Nothing -> Right s {edMenu = Nothing}

-- | What a register named for 'AskRegister' is used for.
registerCommand :: RegisterUse -> Register -> Command app m
registerCommand = \case
  StoreInRegister -> CopyToRegister
  InsertFromRegister -> InsertRegister

-- | The text a quoted insert inserts for a key: what it types ('keyText',
-- so a shifted symbol too, all of it), or the control character it stands
-- for ('controlChar': C-j a line feed, Tab a tab).
quoted :: KeyEvent -> Maybe Text
quoted e = keyText e <|> (T.singleton <$> controlChar e.chord)

-- | A command.
command :: Plugins -> Time -> Command app m -> EditorState app -> (EditorState app, [Request app])
command p t cmd s0 = settle s0 $ case cmd of
  Move LineUp | onFirstLine buffer x -> history Older s
  Move LineDown | onLastLine buffer x -> history Newer s
  HistoryPrev -> history Older s
  HistoryNext -> history Newer s
  Move m | Just txt <- hinted m -> edited (editWith t (Insert txt) s, [])
  _ -> edited (other cmd)
  where
    -- Browsing ends when the text is changed by anything but the history,
    -- so a motion in a recalled entry, and C-p from its first line, go on
    -- browsing.
    edited (s', rs) = (if s'.revision /= s0.revision then s' {edBrowse = Nothing} else s', rs)
    other = \case
      DeleteOrEndInput | isEmpty buffer -> (s, [EndInput])
      AcceptOrNewline -> decide t (p.validate s0.revision buffer) s
      ExpandSelection -> expand
      ShrinkSelection -> case s.edExpanded of
        sel : rest -> (s {edUndo = reselect sel s.edUndo, edExpanded = rest}, [])
        [] -> (editorCommand s, [])
      EditExternal -> (editorCommand s, [EditExternally s0.revision buffer])
      App a -> (editorCommand s, [RunApp a])
      QuotedInsert -> (editorCommand s {edAwait = Just Quoted}, [])
      OpenMenu Completions -> case (s0.edCompletions, s0.edMenu) of
        -- 'command' settles what this does, so the candidate is an edit here.
        (Just cs, _)
          | covers cs x -> (either (uncurry (editWith t)) id (openMenu cs (editorCommand s)), [])
        (_, Just MenuWanted) -> (editorCommand s, [])
        _ -> (editorCommand s {edMenu = Just MenuWanted}, [WantCompletion s0.revision buffer x])
      -- A history move still owed is dropped, so its answer cannot change
      -- the input under the search.
      HistorySearch k ->
        searchWith (searchMove k) Searching {widget = search, since = s0.revision, query = Nothing, deferred = Seq.empty} (editorCommand s {edBrowse = (\b -> b {asked = Nothing}) <$> s.edBrowse})
      AskRegister use -> (editorCommand s {edAwait = Just (NameRegister use)}, [])
      c -> (editWith t c s, [])
    -- What every command forgets, before it does anything, so no branch
    -- can miss it: any but structural selection forgets the selections it
    -- replaced, and any but 'OpenMenu' a menu still waiting for its
    -- completions, so a motion, a history key or C-g before they come
    -- keeps it shut. Every branch starts from @s@, never @s0@.
    s =
      s0
        { edExpanded = case cmd of
            ExpandSelection -> s0.edExpanded
            ShrinkSelection -> s0.edExpanded
            _ -> [],
          edMenu = case cmd of OpenMenu _ -> s0.edMenu; _ -> Nothing
        }
    buffer = s0.state.buffer
    x = s0.state.cursor
    -- A motion forward from the end of the input takes the hint, as fish
    -- takes its suggestion: all of it, or a word of it for 'NextWord'.
    hinted m = do
      h@(Hint whole) <- s0.edHint
      guard (x == extent buffer)
      case m of
        NextWord -> Just (firstWord h)
        _ | m `elem` [NextCluster, LineEnd, BufferEnd] -> Just whole
        _ -> Nothing
    expand =
      let sel = s0.state.selection
          r = fromMaybe (range sel.cursor sel.cursor) (region sel)
       in case p.enclosing buffer r of
            Just r'
              | r' /= r && r'.start <= r.start && r.end <= r'.end ->
                  (s {edUndo = reselect (Selection r'.end (Just r'.start)) s.edUndo, edExpanded = sel : s.edExpanded}, [])
            _ -> (editorCommand s, [])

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
  -- The line break changes the text, which ends any browsing, as it does
  -- for every command ('command').
  Incomplete (Indent i) -> ((editWith t (Insert ("\n" <> i)) s) {edBrowse = Nothing}, [])
  Invalid d -> (editorCommand s {edDiagnostic = Just d}, [])
  NotReady -> (s {edHold = Just (Hold s.revision Seq.empty)}, [WantValidity s.revision s.state.buffer])

-- | An answer.
answer :: Plugins -> Time -> Answer -> EditorState app -> (EditorState app, [Request app])
answer p t a s = case a of
  Completed r cs
    | not (current r) -> (s, [])
    | Just MenuWanted <- s.edMenu, covers cs s.state.cursor -> either (uncurry (command p t)) (,[]) (openMenu cs s')
    | otherwise -> (s', [])
    where
      -- A menu waiting for completions that are not for the cursor gives
      -- up, so Tab asks again.
      s' = s {edCompletions = Just cs, edMenu = case s.edMenu of Just MenuWanted -> Nothing; waiting -> waiting}
  Hinted r h -> (if current r then s {edHint = h} else s, [])
  -- The editor's text ends a search, as C-g would, so the text replaces
  -- the input the search left alone, not under a match still shown. Input
  -- the search kept back for its answer then goes as it would after C-g.
  Edited r txt
    | current r ->
        let kept = maybe Seq.empty (.deferred) s.edSearch
         in foldl' replay (command p t (ReplaceAll (lineFeeds txt)) (resetKeys s {edSearch = Nothing})) kept
    | otherwise -> (s, [])
  -- Nothing that changes the text gets past a hold, so the held revision
  -- is still the current one.
  Validated r v -> case s.edHold of
    Just (Hold r' held)
      | r == r' -> foldl' replay (settle s (decide t v s {edHold = Nothing})) held
    _ -> (s, [])
  -- The search's answer, or, for a text the search no longer has, only
  -- the end of its query, so typing that text again asks anew.
  Recalled q es
    | Just se <- s.edSearch,
      se.query == Just q ->
        let add = if q.matching == se.widget.needle then addMatches q.limit [e | HistoryEntry e <- es] else id
         in -- The input kept back for this answer goes again, and waits
            -- again if the match it would take is still to come.
            foldl' replay (searchWith add se {query = Nothing, deferred = Seq.empty} s) se.deferred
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
    replay (s', rs) (t', i) = second (rs <>) (step p t' i s')

-- | Which way through the history.
data Direction = Older | Newer

-- | A history command: browsing starts over the current input, if it has
-- not, and moves one entry.
history :: Direction -> EditorState app -> (EditorState app, [Request app])
history dir s = browse (case dir of Older -> 1; Newer -> -1) b s
  where
    b =
      fromMaybe
        (Browse {draft = s.edUndo, origin = s.revision, entries = Seq.empty, searched = 0, shown = 0, exhausted = False, asked = Nothing})
        s.edBrowse

-- | Move @n@ entries back (or on, if negative) through the history, as far
-- as there are entries, and ask for more if they run out; a move that is
-- owed waits for the answer.
browse :: Int -> Browse -> EditorState app -> (EditorState app, [Request app])
browse n b0 s
  | target > loaded && not b.exhausted =
      let waiting q = show' loaded (Just (q, target - loaded))
       in case b.asked of
            Just (q, _) -> (waiting q, [])
            Nothing ->
              let q = HistoryQuery {from = b.origin, matching = "", skip = fromIntegral (loaded - b.searched), limit = historyPage}
               in (waiting q, [WantHistory q])
  | otherwise = (show' (max 0 (min loaded target)) (second (const 0) <$> b.asked), [])
  where
    -- Leaving the input, browsing keeps it as it is now, so a motion made
    -- in it since browsing started is there on the way back.
    b = if b0.shown == 0 then b0 {draft = s.edUndo} else b0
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
      | otherwise = (\e -> entryTree e Nothing s) <$> Seq.lookup (i - 1) b.entries

-- | The editor with a history entry, or a search's match, as its input:
-- an undo tree of its own, the cursor at an offset, or at the end.
entryTree :: Text -> Maybe (Offset 'CodePoint) -> EditorState app -> EditorState app
entryTree e at s = newTree (undoable (maybe id (setSelection . collapsed) at (withBuffer (fromText e) s.state))) s

-- | The editor with another undo tree in place of its own: the revision
-- moves on to the next count of trees, and the kill ring and registers
-- carry over, since they belong to the editor, not to one input.
newTree :: Undoable -> EditorState app -> EditorState app
newTree u s = s {edUndo = carrying s.state u, edTrees = s.edTrees + 1, edExpanded = []}

-- | The editor with an empty input, as after a submission or an
-- interruption: the kill ring and the registers stay.
fresh :: EditorState app -> EditorState app
fresh s =
  clearAnswers (newTree (undoable (withBuffer mempty s.state)) (resetKeys s)) {edHold = Nothing, edBrowse = Nothing, edSearch = Nothing}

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
        rs <> [WantHint s.revision s.state.buffer | not (isEmpty s.state.buffer)]
      )

-- | The editor without the answers and the reason about its text, and the
-- menu made of them.
clearAnswers :: EditorState app -> EditorState app
clearAnswers s = s {edHint = Nothing, edCompletions = Nothing, edDiagnostic = Nothing, edMenu = Nothing}

-- | A letter with ctrl.
control :: Char -> KeyChord
control = withCtrl . key . Char
