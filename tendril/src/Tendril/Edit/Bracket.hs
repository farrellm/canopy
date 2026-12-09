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

-- | A bracket, and which way it faces.
data Bracket = Opening BracketKind | Closing BracketKind

-- | A kind of bracket.
data BracketKind = Round | Square | Curly
  deriving stock (Eq)

-- | The bracket a cluster starts with, if any.
bracket :: Text -> Maybe Bracket
bracket t = case T.uncons t of
  Just ('(', _) -> Just (Opening Round)
  Just ('[', _) -> Just (Opening Square)
  Just ('{', _) -> Just (Opening Curly)
  Just (')', _) -> Just (Closing Round)
  Just (']', _) -> Just (Closing Square)
  Just ('}', _) -> Just (Closing Curly)
  _ -> Nothing
