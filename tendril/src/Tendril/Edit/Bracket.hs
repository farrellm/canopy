{-# LANGUAGE StrictData #-}

-- | Brackets as structure (DESIGN.md §5.5): the innermost pair around a
-- range, the editor's default @enclosing@ plug-in, which
-- 'Tendril.Edit.Command.ExpandSelection' selects with. Like a motion
-- ("Tendril.Edit.Motion"), it reads only the text it passes over (D34).
module Tendril.Edit.Bracket
  ( bracketEnclosing,
  )
where

import Data.Text qualified as T
import Tendril.Text.Buffer (Buffer, clusterEnd, clustersBefore, clustersFrom)
import Tendril.Text.Units (Range, Unit (..), range)

-- $setup
-- >>> import Tendril.Text.Units (offset)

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
  ((start, _), open) <- unmatched Closing (clustersBefore b r.start)
  (c, close) <- unmatched Opening (clustersFrom b r.end)
  guard (open == close)
  pure (range start (clusterEnd c))

-- | Walking away from the range, the first bracket facing back toward it
-- that none passed is waiting for, and its kind. The brackets facing away
-- wait, each for one of its kind; 'Nothing' if one is met by another kind,
-- or if the clusters run out.
unmatched :: Facing -> [(o, Text)] -> Maybe ((o, Text), BracketKind)
unmatched away = go []
  where
    go waiting = \case
      [] -> Nothing
      c@(_, t) : cs -> case bracket t of
        Nothing -> go waiting cs
        Just (f, k)
          | f == away -> go (k : waiting) cs
          | otherwise -> case waiting of
              [] -> Just (c, k)
              k' : rest
                | k == k' -> go rest cs
                | otherwise -> Nothing

-- | Which way a bracket faces.
data Facing = Opening | Closing
  deriving stock (Eq)

-- | A kind of bracket.
data BracketKind = Round | Square | Curly
  deriving stock (Eq)

-- | The bracket a cluster starts with, if any, and which way it faces.
bracket :: Text -> Maybe (Facing, BracketKind)
bracket t = case T.uncons t of
  Just ('(', _) -> Just (Opening, Round)
  Just ('[', _) -> Just (Opening, Square)
  Just ('{', _) -> Just (Opening, Curly)
  Just (')', _) -> Just (Closing, Round)
  Just (']', _) -> Just (Closing, Square)
  Just ('}', _) -> Just (Closing, Curly)
  _ -> Nothing
