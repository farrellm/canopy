{-# LANGUAGE StrictData #-}

-- | Incremental history search (DESIGN.md §5.5, §8.8): Emacs's @C-r@ and
-- @C-s@ over the history, a text typed a character at a time and the
-- entries that contain it, newest first, one of them shown.
--
-- A t'Search' is the widget's state, and pure: the editor asks the history
-- for matches a page at a time ('wants' says from where), and gives the
-- answer to 'addMatches'. A move past the matches loaded waits for them, as
-- browsing the history does. A new text keeps the match shown while it
-- still contains the text, as Emacs's isearch does: the match stays on show
-- until the new text's matches find it again, and moves go on from it. The
-- search leaves the input alone; the editor puts the match shown into it
-- only when the search is accepted.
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
    missed :: Bool,
    -- | The match kept on show for a new text, until the text's matches
    -- loaded find it ('at' is then 'Nothing').
    held :: Maybe Text,
    -- | Moves made while 'held' is waiting: older ones count up, newer
    -- ones down.
    shift :: Int
  }
  deriving stock (Eq, Show)

instance HasField "needle" Search Text where
  getField = (.needle')

-- | A search for nothing yet.
search :: Search
search = Search "" Seq.empty Set.empty 0 False Nothing Nothing False Nothing 0

-- | The search for a new text, its matches forgotten. It keeps the match
-- shown if that contains the text, with any move still owed, and otherwise
-- looks for the newest match.
searchFor :: Text -> Search -> Search
searchFor t s
  | T.null t = search {needle' = t}
  | Just (m, k) <- kept, t `T.isInfixOf` m = fresh {held = Just m, shift = k}
  | otherwise = fresh {goal = Just 0}
  where
    fresh = search {needle' = t}
    kept = case (s.held, s.at) of
      (Just m, _) -> Just (m, s.shift)
      (_, Just i) -> do
        m <- Seq.lookup i s.found
        pure (m, maybe 0 (subtract i) s.goal)
      _ -> Nothing

-- | The text searched for, with more typed after it. The match shown stays
-- while it contains the longer text; otherwise the search starts again from
-- the newest entry.
--
-- >>> fmap fst (showing (typeText "b" (older (addMatches 64 ["ab", "xa"] (typeText "a" search)))))
-- Nothing
-- >>> fmap fst (showing (typeText "c" answered))
-- Nothing
-- >>> fmap fst (showing (typeText "c" (older (addMatches 64 ["ab", "ac"] (typeText "a" search)))))
-- Just "ac"
typeText :: Text -> Search -> Search
typeText t s = searchFor (s.needle' <> t) s

-- | The text searched for, without its last cluster. The match shown stays,
-- since it contains the shorter text.
--
-- >>> (deleteBack (typeText "ae\x0301" search)).needle
-- "a"
-- >>> fmap fst (showing (deleteBack (older answered)))
-- Just "cab"
deleteBack :: Search -> Search
deleteBack s = searchFor (T.concat (fromMaybe [] (viaNonEmpty init (clusters s.needle')))) s

-- | The next older match, once it is loaded.
--
-- >>> fmap fst (showing (older answered))
-- Just "cab"
-- >>> failing (older (older answered))
-- True
older :: Search -> Search
older s
  | T.null s.needle' = s
  | isJust s.held = s {shift = s.shift + 1}
  -- A move that waits for its match has not failed yet.
  | otherwise = resolve s {goal = Just (maybe (maybe 0 (+ 1) s.at) (+ 1) s.goal), missed = False}

-- | The next newer match; at the newest, the search fails.
--
-- >>> fmap fst (showing (newer (older answered)))
-- Just "ab"
-- >>> failing (newer answered)
-- True
newer :: Search -> Search
newer s
  | isJust s.held = s {shift = s.shift - 1}
  | otherwise = case s.goal <|> s.at of
      Just i | i > 0 -> resolve s {goal = Just (i - 1), missed = False}
      _ -> s {missed = not (T.null s.needle')}

-- | Show the match a move waits for, if it is loaded; fail if there are no
-- more. A match held on show for a new text is found again first, and the
-- moves made meanwhile go on from it; if the history no longer gives it,
-- they go on from the newest.
resolve :: Search -> Search
resolve s = case s.held of
  Just m
    | Just j <- Seq.elemIndexL m s.found -> moved j
    | s.exhausted -> moved 0
    | otherwise -> s
  Nothing -> resolveGoal s
  where
    s' = s {held = Nothing, shift = 0}
    shownAt j = Just j <* Seq.lookup j s.found
    moved j
      | s.shift > 0 = resolveGoal s' {at = shownAt j, goal = Just (j + s.shift)}
      | j + s.shift < 0 = s' {at = shownAt 0, missed = True}
      | otherwise = resolveGoal s' {goal = Just (j + s.shift)}

-- | Show the match a move waits for, if it is loaded; fail if there are no
-- more.
resolveGoal :: Search -> Search
resolveGoal s = case s.goal of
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
wants s
  | s.exhausted = Nothing
  | isJust s.held = Just s.fetched
  | otherwise = case s.goal of
      Just i | i >= Seq.length s.found -> Just s.fetched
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
-- >>> showing (deleteBack answered)
-- Just ("ab",Offset 0)
showing :: Search -> Maybe (Text, Offset 'CodePoint)
showing s = do
  m <- s.held <|> (s.at >>= (`Seq.lookup` s.found))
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
