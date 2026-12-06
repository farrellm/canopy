{-# LANGUAGE StrictData #-}

-- | Incremental history search (DESIGN.md §5.5, §8.8): Emacs's @C-r@ and
-- @C-s@ over the history, a text typed a character at a time and the
-- entries that contain it, newest first, one of them shown.
--
-- A t'Search' is the widget's state, and pure: the editor asks the history
-- for matches a page at a time ('wants' says from where), and gives the
-- answer to 'addMatches'. A move past the matches loaded waits for them, as
-- browsing the history does. The search leaves the input alone; the editor
-- puts the match shown into it only when the search is accepted.
module Tendril.Widget.Search
  ( Search,
    search,
    typeText,
    deleteBack,
    older,
    newer,
    wants,
    addMatches,
    showing,
    failing,
    searchLine,
  )
where

import Data.Sequence qualified as Seq
import Data.Set qualified as Set
import Data.Text qualified as T
import GHC.Records (HasField (..))
import Tendril.Render.Doc (Inline (..), Line (..))
import Tendril.Render.Style (Style, plain)
import Tendril.Text.Grapheme (clusters)
import Tendril.Text.Units (Offset, Unit (..), offset)

-- $setup
-- >>> let answered = addMatches 64 ["ab", "cab", "ab"] (typeText "ab" search)

-- | A search: the text searched for, the matches loaded, and the one shown.
-- Read @s.needle@, the text.
data Search = Search
  { needle' :: Text,
    -- | The distinct matches loaded, newest first.
    found :: Seq Text,
    -- | 'found', as a set, to drop a repeat.
    seen :: Set Text,
    -- | How many matches the history has returned for the text, repeats
    -- included: where the next page starts.
    fetched :: Word,
    -- | No matches are older than these.
    exhausted :: Bool,
    -- | The match shown, as its place in 'found'.
    at :: Maybe Int,
    -- | The match a move is waiting for, past the matches loaded.
    goal :: Maybe Int,
    -- | The last move found nothing.
    missed :: Bool
  }
  deriving stock (Eq, Show)

instance HasField "needle" Search Text where
  getField = (.needle')

-- | A search for nothing yet.
search :: Search
search = Search "" Seq.empty Set.empty 0 False Nothing Nothing False

-- | The search for a text with its matches forgotten, looking for the
-- newest one.
for :: Text -> Search
for t = search {needle' = t, goal = if T.null t then Nothing else Just 0}

-- | The text searched for, with more typed after it; the search starts
-- again from the newest entry.
typeText :: Text -> Search -> Search
typeText t s = for (s.needle' <> t)

-- | The text searched for, without its last cluster.
--
-- >>> (deleteBack (typeText "ae\x0301" search)).needle
-- "a"
deleteBack :: Search -> Search
deleteBack s = for (T.concat (fromMaybe [] (viaNonEmpty init (clusters s.needle'))))

-- | The next older match, once it is loaded.
--
-- >>> fmap fst (showing (older answered))
-- Just "cab"
-- >>> failing (older (older answered))
-- True
older :: Search -> Search
older s
  | T.null s.needle' = s
  -- A move that waits for its match has not failed yet.
  | otherwise = resolve s {goal = Just (maybe (maybe 0 (+ 1) s.at) (+ 1) s.goal), missed = False}

-- | The next newer match; at the newest, the search fails.
--
-- >>> fmap fst (showing (newer (older answered)))
-- Just "ab"
-- >>> failing (newer answered)
-- True
newer :: Search -> Search
newer s = case s.goal <|> s.at of
  Just i | i > 0 -> resolve s {goal = Just (i - 1), missed = False}
  _ -> s {missed = not (T.null s.needle')}

-- | Show the match a move waits for, if it is loaded; fail if there are no
-- more.
resolve :: Search -> Search
resolve s = case s.goal of
  Just i
    | i < Seq.length s.found -> s {at = Just i, goal = Nothing, missed = False}
    | s.exhausted -> s {goal = Nothing, missed = True}
  _ -> s

-- | Where the history should be asked from, as the number of the newest
-- matches to pass over, if a move waits for matches not loaded yet.
--
-- >>> wants (typeText "a" search)
-- Just 0
-- >>> wants search
-- Nothing
wants :: Search -> Maybe Word
wants s = case s.goal of
  Just i | i >= Seq.length s.found && not s.exhausted -> Just s.fetched
  _ -> Nothing

-- | The history's answer: a page of matches for the text, newest first,
-- fewer than the limit asked for when there are no more. A repeat of a
-- match loaded already is dropped.
addMatches :: Word -> [Text] -> Search -> Search
addMatches limit es s =
  resolve
    s
      { found = s.found <> Seq.fromList new,
        seen = seen',
        fetched = s.fetched + fromIntegral (length es),
        exhausted = fromIntegral (length es) < limit
      }
  where
    (new, seen') = foldl' keep ([], s.seen) es & first reverse
    keep (acc, sn) e
      | e `Set.member` sn = (acc, sn)
      | otherwise = (e : acc, Set.insert e sn)

-- | The match shown, and where the text searched for starts in it (its
-- end, if the history matched it otherwise).
--
-- >>> showing answered
-- Just ("ab",Offset 0)
showing :: Search -> Maybe (Text, Offset 'CodePoint)
showing s = do
  i <- s.at
  m <- Seq.lookup i s.found
  -- 'T.breakOn' fails on an empty text; a search for nothing shows
  -- nothing, but 'showing' stays total without relying on that.
  let (before, rest) = if T.null s.needle' then ("", m) else T.breakOn s.needle' m
  pure (m, offset (fromIntegral (T.length (if T.null rest then m else before))))

-- | Whether the search has failed: the last move found nothing, or there is
-- no match at all.
failing :: Search -> Bool
failing s = s.missed || (not (T.null s.needle') && s.exhausted && Seq.null s.found)

-- | The search's own line, below the input: what is searched for, and
-- whether it failed, the label in a style.
searchLine :: Style -> Search -> Line
searchLine st s =
  Line
    [ Run st (if failing s then "failing history search: " else "history search: "),
      Run plain s.needle'
    ]
