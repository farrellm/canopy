{-# LANGUAGE RoleAnnotations #-}
{-# LANGUAGE StrictData #-}

-- | Edit commands and the state they edit (DESIGN.md §5.4).
--
-- Every edit is a 'Command' value, indexed by the kind of mode it may be
-- bound in, so that a keymap of one mode cannot hold another's commands; and
-- by the application's own commands, which tendril carries but does not
-- interpret. 'apply' runs the commands that edit the text, the cursor, the
-- selection, the kill ring and the registers. It leaves undo and redo to
-- "Tendril.Edit.Undo", and the rest (history, accepting the input, the
-- application's) to the editor (@Tendril.Editor@, §5.8).
--
-- __Positions.__ An t'EditState' keeps its cursor and anchor as code point
-- offsets, always on cluster boundaries: a motion moves between boundaries,
-- and after an edit each is moved to one, forward after an insertion (the
-- inserted text may have joined the cluster after it, and typing goes on
-- after what was typed) and back after a deletion (the text on each side may
-- have joined into one cluster). Code point offsets, not grapheme ones,
-- because the rope splits at a code point in time logarithmic in its
-- length, and finding the boundaries near one reads only the text near it,
-- where a grapheme offset is counted from the start of the buffer (D34).
module Tendril.Edit.Command
  ( -- * Commands
    ModeKind (..),
    Command (..),
    RegisterUse (..),
    MenuId (..),
    SearchKind (..),

    -- * Editing
    EditState,
    editState,
    withBuffer,
    withClipboard,
    apply,
    interrupt,
    setSelection,

    -- * Undoing
    Snapshot,
    snapshot,
    restore,
  )
where

import Data.Text qualified as T
import GHC.Records (HasField (..))
import Tendril.Edit.KillRing (KillRing, appendKill, current, emptyKillRing, kill, prependKill, rotate)
import Tendril.Edit.Motion (Motion (..), Target (..), target)
import Tendril.Edit.Register (Register, Registers, emptyRegisters, recall, store)
import Tendril.Edit.Selection (Selection (..), collapsed, region)
import Tendril.Text.Buffer (Buffer, ceilingBoundary, extent, floorBoundary, replace, slice)
import Tendril.Text.Units (Offset, Range, Unit (..), fromOffset, offset, range)

-- $setup
-- >>> import Tendril.Edit.Motion (Motion (..))
-- >>> import Tendril.Edit.Selection (Selection (..))
-- >>> import Tendril.Text.Units (offset)

-- | The kinds of mode a keymap is for. A command that only makes sense in
-- one kind (a vi operator in normal mode) is indexed by it, and one that
-- makes sense in every kind is polymorphic in it. Vi's commands arrive with
-- its keymap (M6.1), and Helix's kinds with its (M6.2).
data ModeKind = Emacs | ViInsert | ViNormal
  deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | An edit, or a request of the editor, that a key can be bound to, in
-- modes of kind @m@, with the application's commands of type @app@.
type role Command representational nominal

-- The mode is the guarantee, so a coercion may not change it (D30): while
-- every command is polymorphic in it, GHC would infer a phantom role.
data Command app (m :: ModeKind) where
  -- | Insert text at the cursor.
  Insert :: Text -> Command app m
  -- | Insert a line feed, whether or not the input is complete.
  ForceNewline :: Command app m
  -- | Move the cursor; an active selection keeps its anchor.
  Move :: Motion -> Command app m
  -- | Move the cursor, starting a selection at it if none is active.
  Select :: Motion -> Command app m
  -- | Start a selection at the cursor (Emacs's @set-mark-command@).
  SetMark :: Command app m
  -- | End the selection, keeping the cursor.
  Deselect :: Command app m
  -- | Delete the text between the cursor and where a motion would take it.
  Delete :: Motion -> Command app m
  -- | Delete it, onto the kill ring. A kill straight after a kill joins its
  -- entry, at the end going forward and at the start going back; a kill of
  -- nothing adds no entry and does not break the run.
  Kill :: Motion -> Command app m
  -- | Kill the selected text. With nothing selected it is a kill of
  -- nothing. It never joins a kill: a kill ends the selection, and any
  -- command that starts one ends the run of kills.
  KillSelection :: Command app m
  -- | Copy the selected text onto the kill ring, and end the selection. A
  -- copy of nothing adds no entry.
  CopySelection :: Command app m
  -- | Insert the kill ring's current entry.
  Yank :: Command app m
  -- | Straight after a yank, replace what it inserted with the kill ring's
  -- next older entry, moving its yank pointer (Emacs's @yank-pop@).
  YankPop :: Command app m
  -- | Store the selected text in a register, and end the selection.
  CopyToRegister :: Register -> Command app m
  -- | Insert what a register holds.
  InsertRegister :: Register -> Command app m
  -- | Read a register's name from the next key, and then store the
  -- selection in it or insert what it holds (the editor's, which makes the
  -- 'CopyToRegister' or 'InsertRegister'; Emacs's @C-x r s@ and @C-x r i@).
  AskRegister :: RegisterUse -> Command app m
  -- | Insert the next key's character, a control character included
  -- (the editor's; Emacs's @C-q@).
  QuotedInsert :: Command app m
  -- | Delete the next cluster, or on an empty input end it (the editor's
  -- check; readline's @delete-char-or-eof@, on C-d). As an edit it is
  -- @'Delete' 'NextCluster'@.
  DeleteOrEndInput :: Command app m
  -- | Replace the whole text, putting the cursor at its end (an answer from
  -- the external editor, §5.5).
  ReplaceAll :: Text -> Command app m
  -- | Replace a range of the text, putting the cursor after what replaced
  -- it (a completion accepted, §5.5). Each end is moved outward onto a
  -- boundary, and an end past the text to its end.
  ReplaceRange :: Range 'CodePoint -> Text -> Command app m
  -- | Undo the last edit ("Tendril.Edit.Undo"'s, not 'apply''s).
  Undo :: Command app m
  -- | Redo the edit undone last from here ("Tendril.Edit.Undo"'s).
  Redo :: Command app m
  -- | Submit the input if the validator finds it complete, or insert a line
  -- feed (the editor's, §5.5).
  AcceptOrNewline :: Command app m
  -- | Recall the previous history entry (the editor's).
  HistoryPrev :: Command app m
  -- | Recall the next history entry (the editor's).
  HistoryNext :: Command app m
  -- | Search the history as the text typed next says, a match at a time
  -- in this direction (the editor's, M2.12).
  HistorySearch :: SearchKind -> Command app m
  -- | Open a menu, or move to its next item if it is open (the editor's,
  -- M2.12).
  OpenMenu :: MenuId -> Command app m
  -- | Select the syntax node around the selection (the editor's, through
  -- its @enclosing@ plug-in, §5.5).
  ExpandSelection :: Command app m
  -- | Undo an 'ExpandSelection' (the editor's).
  ShrinkSelection :: Command app m
  -- | Edit the input in @$EDITOR@ (the editor's).
  EditExternal :: Command app m
  -- | One of the application's own commands, which tendril passes on.
  App :: app -> Command app m

deriving stock instance (Eq app) => Eq (Command app m)

-- | What 'AskRegister' does with the register the next key names.
data RegisterUse
  = -- | Store the selection in it ('CopyToRegister').
    StoreInRegister
  | -- | Insert what it holds ('InsertRegister').
    InsertFromRegister
  deriving stock (Eq, Ord, Show, Enum, Bounded)

deriving stock instance (Show app) => Show (Command app m)

-- | Which menu 'OpenMenu' opens.
data MenuId
  = -- | The completions for the text at the cursor (§5.5).
    Completions
  deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | Which way 'HistorySearch' searches.
data SearchKind
  = -- | Back, to older entries (Emacs's @C-r@).
    SearchBackward
  | -- | On, to newer entries (Emacs's @C-s@).
    SearchForward
  deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | The text being edited, the cursor and selection in it, and what the
-- editing commands keep between them. Read its parts as @s.buffer@,
-- @s.cursor@, @s.selection@, @s.killRing@ and @s.registers@; only 'apply'
-- and 'restore' change them, which keeps the cursor and the anchor on
-- cluster boundaries.
--
-- @s.version@ counts the changes to the text: a command that changed it
-- leaves a greater version, and one that did not (a motion, a deletion at
-- the start, a yank of an empty ring) leaves the same. 'restore' and
-- 'withBuffer' always count it on, even when the text they put in is the
-- same, since only comparing the texts would tell. So an equal version
-- means an equal text, though a greater one may not mean a different one.
-- It is how the undo tree knows an edit happened, and the editor's
-- revision (§5.5), without comparing texts. Two states are equal only with
-- equal versions.
data EditState = EditState
  { stateBuffer :: Buffer,
    stateSelection :: Selection,
    -- | The goal column a vertical motion left ("Tendril.Edit.Motion").
    stateGoal :: Maybe Word,
    stateKillRing :: KillRing,
    stateRegisters :: Registers,
    -- | What the last command was, for the commands that act differently
    -- straight after another.
    stateChain :: Chain,
    -- | How many times the text has changed.
    stateVersion :: Word
  }
  deriving stock (Eq, Show)

-- | What the last command left for the next one.
data Chain
  = -- | Nothing.
    Unchained
  | -- | It killed, so a kill now joins its entry.
    Killed
  | -- | It yanked this many code points from here, which a yank-pop replaces.
    Yanked (Offset 'CodePoint) Word
  deriving stock (Eq, Show)

instance HasField "buffer" EditState Buffer where
  getField = (.stateBuffer)

instance HasField "cursor" EditState (Offset 'CodePoint) where
  getField s = s.stateSelection.cursor

instance HasField "selection" EditState Selection where
  getField = (.stateSelection)

instance HasField "killRing" EditState KillRing where
  getField = (.stateKillRing)

instance HasField "registers" EditState Registers where
  getField = (.stateRegisters)

instance HasField "version" EditState Word where
  getField = (.stateVersion)

-- | A buffer to edit, with the cursor at its end, nothing selected, nothing
-- killed and no register holding anything.
editState :: Buffer -> EditState
editState b = EditState b (collapsed (extent b)) Nothing emptyKillRing emptyRegisters Unchained 0

-- | The state with its text replaced (a history entry recalled), the cursor
-- at the end and nothing selected; the kill ring and registers stay, and the
-- version goes on counting.
withBuffer :: Buffer -> EditState -> EditState
withBuffer b s = (editState b) {stateKillRing = s.stateKillRing, stateRegisters = s.stateRegisters, stateVersion = s.stateVersion + 1}

-- | The first state with the second's kill ring and registers, and the
-- rest its own (the input history browsed over, put back as browsing left
-- them). The text is unchanged, so the version is too.
--
-- >>> k = apply (Kill PrevWord) (editState "ab cd")
-- >>> fmap (\s -> (s.buffer, current s.killRing)) (withClipboard <$> k <*> pure (editState "x"))
-- Just ("x",Just "cd")
withClipboard :: EditState -> EditState -> EditState
withClipboard from s = s {stateKillRing = from.stateKillRing, stateRegisters = from.stateRegisters}

-- | The state after an editing command; or 'Nothing' for a command that is
-- not an edit: undo and redo ("Tendril.Edit.Undo"'s), and the editor's
-- (history, accepting the input, structural selection, the external editor,
-- the application's). After running one of the editor's, it passes its
-- state through 'interrupt', so that a
-- yank-pop or a kill after it does not act as if straight after the yank or
-- kill before it.
--
-- >>> s = editState "ab cd"
-- >>> fmap (\s' -> (s'.buffer, s'.cursor)) (apply (Kill PrevWord) s)
-- Just ("ab ",Offset 3)
-- >>> apply (HistoryPrev :: Command () 'Emacs) s
-- Nothing
apply :: Command app m -> EditState -> Maybe EditState
apply cmd s0 = case cmd of
  Insert t -> Just (insert t s)
  ForceNewline -> Just (insert "\n" s)
  Move m -> Just (moveBy m s0.stateSelection.anchor)
  Select m -> Just (moveBy m (s0.stateSelection.anchor <|> Just x))
  SetMark -> Just s {stateSelection = Selection x (Just x)}
  Deselect -> Just s {stateSelection = collapsed x}
  Delete m -> Just (cut (motionRange m) s)
  Kill m ->
    let p = (moveTo m).position
     in Just (killRange (if p < x then Backward else Forward) (range x p))
  -- Only a kill of nothing can follow a kill (every kill ends the
  -- selection), so the direction is never read for a join.
  KillSelection -> Just (killRange Forward (fromMaybe (range x x) selected))
  CopySelection -> Just $ case selected of
    Just r | r.start /= r.end -> deselected {stateKillRing = kill (slice r b) s.stateKillRing}
    _ -> deselected
  Yank -> Just (maybe s yank (current s.stateKillRing))
  YankPop -> Just $ case s0.stateChain of
    Yanked at n ->
      let ring = rotate s.stateKillRing
          t = fromMaybe "" (current ring)
       in (insertOver (range at (plus at n)) t s) {stateKillRing = ring, stateChain = Yanked at (len t)}
    _ -> s
  CopyToRegister r -> Just (maybe s (\rg -> deselected {stateRegisters = store r (slice rg b) s.stateRegisters}) selected)
  InsertRegister r -> Just (maybe s (`insert` s) (recall r s.stateRegisters))
  DeleteOrEndInput -> apply (Delete NextCluster) s0
  ReplaceAll t -> Just (insertOver (range (offset 0) (extent b)) t s)
  ReplaceRange r t ->
    let end = extent b
        clamp o = min o end
        lo = floorBoundary b (clamp r.start)
        hi = ceilingBoundary b (clamp r.end)
     in Just (insertOver (range lo hi) t s)
  Undo -> Nothing
  Redo -> Nothing
  AcceptOrNewline -> Nothing
  HistoryPrev -> Nothing
  HistoryNext -> Nothing
  HistorySearch _ -> Nothing
  OpenMenu _ -> Nothing
  ExpandSelection -> Nothing
  ShrinkSelection -> Nothing
  EditExternal -> Nothing
  AskRegister _ -> Nothing
  QuotedInsert -> Nothing
  App _ -> Nothing
  where
    b = s0.stateBuffer
    x = s0.stateSelection.cursor
    -- Every command but a vertical motion forgets the goal column, and
    -- every one but a kill or a yank ends a chain.
    s = s0 {stateGoal = Nothing, stateChain = Unchained}
    deselected = s {stateSelection = collapsed x}
    selected = region s0.stateSelection
    moveTo = target b s0.stateGoal x
    moveBy m anchor =
      let t = moveTo m
       in s {stateSelection = Selection t.position anchor, stateGoal = t.goal}
    motionRange m = range x (moveTo m).position
    -- A kill of nothing kills nothing, but as in Emacs it is still a kill:
    -- it ends the selection, and a chain of kills goes on through it.
    killRange dir r
      | r.start == r.end = deselected {stateChain = if s0.stateChain == Killed then Killed else Unchained}
      | otherwise =
          let t = slice r b
              ring = case (s0.stateChain, dir) of
                (Killed, Forward) -> appendKill t s.stateKillRing
                (Killed, Backward) -> prependKill t s.stateKillRing
                _ -> kill t s.stateKillRing
           in (cut r s) {stateKillRing = ring, stateChain = Killed}
    yank t = (insert t s) {stateChain = Yanked x (len t)}

-- | What a command the editor ran (one 'apply' returns 'Nothing' for) leaves
-- of the state: it ends a run of kills, a yank's claim on a yank-pop and a
-- run of vertical motions, as any command but one of those does in Emacs.
--
-- >>> run s cs = foldlM (flip apply) s cs
-- >>> killed = run (editState "ab cd") [Kill PrevWord, Deselect, Kill PrevWord, Yank]
-- >>> fmap (.buffer) (killed >>= apply YankPop)
-- Just "cd"
-- >>> fmap (.buffer) (killed >>= apply YankPop . interrupt)
-- Just "ab "
interrupt :: EditState -> EditState
interrupt s = s {stateGoal = Nothing, stateChain = Unchained}

-- | The state with a selection put in place of its own (the editor's
-- structural selection, §5.5), as 'interrupt' leaves it otherwise. Each end
-- is moved onto a boundary, outward: the end nearer the start back, the
-- other forward, and an end past the text to its end. A selection with no
-- anchor is a cursor, moved back.
--
-- >>> s = setSelection (Selection (offset 1) (Just (offset 3))) (editState "e\x0301\&ab")
-- >>> (s.cursor, s.selection.anchor)
-- (Offset 0,Just (Offset 3))
-- >>> s' = setSelection (Selection (offset 3) (Just (offset 1))) (editState "e\x0301\&ab")
-- >>> (s'.cursor, s'.selection.anchor)
-- (Offset 3,Just (Offset 0))
setSelection :: Selection -> EditState -> EditState
setSelection sel s = (interrupt s) {stateSelection = snapped}
  where
    b = s.stateBuffer
    snapped = case sel.anchor of
      Nothing -> collapsed (floorBoundary b sel.cursor)
      Just a
        | a <= sel.cursor -> Selection (ceilingBoundary b sel.cursor) (Just (floorBoundary b a))
        | otherwise -> Selection (floorBoundary b sel.cursor) (Just (ceilingBoundary b a))

-- | A text and a cursor on one of its boundaries, taken together from a
-- state, for the undo tree to put back. Read them as @p.buffer@ and
-- @p.cursor@.
data Snapshot = Snapshot Buffer (Offset 'CodePoint)
  deriving stock (Eq, Show)

instance HasField "buffer" Snapshot Buffer where
  getField (Snapshot b _) = b

instance HasField "cursor" Snapshot (Offset 'CodePoint) where
  getField (Snapshot _ x) = x

-- | The state's text and cursor.
snapshot :: EditState -> Snapshot
snapshot s = Snapshot s.stateBuffer s.stateSelection.cursor

-- | The state with a snapshot's text and cursor put back, nothing selected,
-- and its version counted on. Like 'interrupt', it ends a run of kills, a
-- yank's claim on a yank-pop (whose range was in the text it replaces) and
-- a run of vertical motions. The kill ring and the registers stay, as in
-- Emacs, where undo does not unkill.
--
-- >>> s = editState "ab"
-- >>> fmap (\s' -> (s'.buffer, s'.cursor)) (restore (snapshot s) <$> apply (Insert "c") s)
-- Just ("ab",Offset 2)
restore :: Snapshot -> EditState -> EditState
restore (Snapshot b x) s =
  (interrupt s) {stateBuffer = b, stateSelection = collapsed x, stateVersion = s.stateVersion + 1}

-- | Which way a kill went from the cursor.
data Direction = Backward | Forward

-- | Insert text at the cursor, ending the selection.
insert :: Text -> EditState -> EditState
insert t s = insertOver (range x x) t s
  where
    x = s.stateSelection.cursor

-- | Replace a range with text, and put the cursor after it, ending the
-- selection: on the boundary at or after the text's end, since the text may
-- have joined the cluster after it.
insertOver :: Range 'CodePoint -> Text -> EditState -> EditState
insertOver r t s
  -- The same text over itself (an empty insertion, a yank-pop round a ring
  -- of one, a completion already typed) is no change, and leaves the
  -- version. The slice costs what reading the range does, which a yank-pop
  -- and a completion have read already; an insertion at a point is checked
  -- without one.
  | unchanged = s {stateSelection = collapsed (ceilingBoundary s.stateBuffer r.end)}
  | otherwise =
      s
        { stateBuffer = b',
          stateSelection = collapsed (ceilingBoundary b' (plus r.start (len t))),
          stateVersion = s.stateVersion + 1
        }
  where
    b' = replace r t s.stateBuffer
    unchanged
      | r.start == r.end = T.null t
      | otherwise = slice r s.stateBuffer == t

-- | Delete a range, and put the cursor where it was, ending the selection:
-- on the boundary at or before it, since the text on each side may have
-- joined into one cluster.
cut :: Range 'CodePoint -> EditState -> EditState
cut r s
  | r.start == r.end = s {stateSelection = collapsed r.start}
  | otherwise =
      s
        { stateBuffer = b',
          stateSelection = collapsed (floorBoundary b' r.start),
          stateVersion = s.stateVersion + 1
        }
  where
    b' = replace r "" s.stateBuffer

len :: Text -> Word
len = fromIntegral . T.length

plus :: Offset 'CodePoint -> Word -> Offset 'CodePoint
plus o n = offset (fromOffset o + n)
