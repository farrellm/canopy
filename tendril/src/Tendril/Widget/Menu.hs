{-# LANGUAGE StrictData #-}

-- | The completion menu (DESIGN.md §5.5, §8.2): the candidates the
-- application gave for the text at the cursor, one of them chosen, drawn as a
-- popup below the cursor a page at a time.
--
-- A t'Menu' is never empty, and its chosen candidate is always one of its
-- own: it is a zipper, so moving and reading are total. The editor opens it
-- on 'Tendril.Edit.Command.OpenMenu' and reads its keys
-- ('Tendril.Editor.step').
module Tendril.Widget.Menu
  ( -- * Completions
    CompletionList (..),
    Candidate (..),

    -- * The menu
    Menu,
    menu,
    next,
    previous,
    selected,

    -- * Drawing it
    MenuStyle (..),
    menuRows,
    menuBox,
    columns,
  )
where

import Data.List.NonEmpty qualified as NE
import Data.Text qualified as T
import GHC.Records (HasField (..))
import Tendril.Render.Doc (Anchor (..), Box, Inline (..), Line (..))
import Tendril.Render.Layout (measure)
import Tendril.Render.Style (Style)
import Tendril.Text.Units (Range, Unit (..))
import Tendril.Text.Width (WidthMode (..))
import Tendril.Widget.Popup (popup)

-- $setup
-- >>> import Tendril.Text.Units (offset, range)
-- >>> let cs = CompletionList (range (offset 0) (offset 2)) [Candidate "print" Nothing, Candidate "property" (Just "type")]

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

-- | An open menu: a list's candidates, one of them chosen. Read
-- @m.replacing@, the range a candidate replaces, and @m.index@, the chosen
-- candidate's place in the list, from 0.
data Menu = Menu
  { menuRange :: Range 'CodePoint,
    -- | The candidates before the chosen one, nearest first.
    menuBefore :: [Candidate],
    menuChosen :: Candidate,
    menuAfter :: [Candidate],
    -- | The columns' widths ('columns') in each width mode, 'Clusters'
    -- first: lazy, so each is measured at most once for the menu, not on
    -- every frame, and kept as the chosen candidate moves.
    menuWidths :: ~((Int, Int), (Int, Int))
  }
  deriving stock (Eq, Show)

instance HasField "replacing" Menu (Range 'CodePoint) where
  getField = (.menuRange)

instance HasField "index" Menu Int where
  getField m = length m.menuBefore

-- | A menu of a list's candidates, the first chosen; 'Nothing' if it has
-- none.
--
-- >>> fmap (.insert) (selected <$> menu cs)
-- Just "print"
menu :: CompletionList -> Maybe Menu
menu l = case l.candidates of
  [] -> Nothing
  c : cs -> Just (Menu l.replacing [] c cs (columns Clusters l.candidates, columns CodePoints l.candidates))

-- | The next candidate chosen, or the first after the last.
--
-- >>> fmap ((.insert) . selected . next) (menu cs)
-- Just "property"
-- >>> fmap ((.insert) . selected . next . next) (menu cs)
-- Just "print"
next :: Menu -> Menu
next m = case m.menuAfter of
  c : cs -> m {menuBefore = m.menuChosen : m.menuBefore, menuChosen = c, menuAfter = cs}
  [] -> case NE.reverse (m.menuChosen :| m.menuBefore) of
    c :| cs -> m {menuBefore = [], menuChosen = c, menuAfter = cs}

-- | The candidate before chosen, or the last before the first.
--
-- >>> fmap ((.insert) . selected . previous) (menu cs)
-- Just "property"
previous :: Menu -> Menu
previous m = case m.menuBefore of
  c : cs -> m {menuBefore = cs, menuChosen = c, menuAfter = m.menuChosen : m.menuAfter}
  [] -> case NE.reverse (m.menuChosen :| m.menuAfter) of
    c :| cs -> m {menuBefore = cs, menuChosen = c, menuAfter = []}

-- | The chosen candidate.
selected :: Menu -> Candidate
selected = (.menuChosen)

-- | The candidates in order.
candidatesOf :: Menu -> [Candidate]
candidatesOf m = reverse m.menuBefore <> (m.menuChosen : m.menuAfter)

-- | How the menu is drawn.
data MenuStyle = MenuStyle
  { -- | A candidate's text, and the margins and cells no text reaches.
    item :: Style,
    -- | The chosen candidate's text.
    chosen :: Style,
    -- | A candidate's detail.
    itemDetail :: Style,
    -- | The chosen candidate's detail.
    chosenDetail :: Style
  }
  deriving stock (Eq, Show)

-- | The most candidates the menu shows at once: 8. A longer list is shown a
-- page at a time, the page that holds the chosen candidate.
menuRows :: Int
menuRows = 8

-- | The menu as a popup below the cursor, measured as a host in the width
-- mode draws it: each candidate's text, then its detail in a column of its
-- own, every row as wide as the widest, so the chosen row is drawn across
-- the popup. A line break or a tab in a candidate is drawn as a space.
menuBox :: WidthMode -> MenuStyle -> Menu -> Box
menuBox mode st m = popup BelowCursor st.item (map row page)
  where
    cs = candidatesOf m
    ix = m.index
    page = take menuRows (drop ((ix `div` menuRows) * menuRows) (zip [0 :: Int ..] cs))
    (textCol, detailCol) = (case mode of Clusters -> fst; CodePoints -> snd) m.menuWidths
    row (i, c) =
      let chosen = i == ix
          (ts, ds) = if chosen then (st.chosen, st.chosenDetail) else (st.item, st.itemDetail)
          d = maybe "" flat c.detail
       in Line $
            [Run ts (pad textCol (flat c.insert))]
              <> [Run ds ("  " <> pad detailCol d) | detailCol > 0]
    pad n t = t <> T.replicate (n - measure mode t) " "

-- | The widths of a list's two columns, as a host in the width mode draws
-- them: the widest candidate's text and the widest detail (0 if none has
-- one).
--
-- >>> import Tendril.Text.Width (WidthMode (..))
-- >>> columns Clusters [Candidate "print" Nothing, Candidate "\x5BBD" (Just "type")]
-- (5,4)
columns :: WidthMode -> [Candidate] -> (Int, Int)
columns mode cs =
  ( foldl' max 0 (map (measure mode . flat . (.insert)) cs),
    foldl' max 0 (map (maybe 0 (measure mode . flat) . (.detail)) cs)
  )

-- | A text with its line breaks and tabs made spaces, for a row.
flat :: Text -> Text
flat = T.map (\ch -> if ch == '\n' || ch == '\r' || ch == '\t' then ' ' else ch)
