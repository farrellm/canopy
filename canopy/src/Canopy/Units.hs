{-# LANGUAGE RoleAnnotations #-}
{-# LANGUAGE StrictData #-}
{-# LANGUAGE UndecidableInstances #-}

-- | Positions that say which coordinate space they are in (DESIGN.md §10.1).
--
-- Canopy meets seven position systems. tendril's 'Offset' carries the unit
-- an offset counts in; a 'Pos' adds the space its line is in: the input
-- being edited, the shadow document the language server sees, the child's
-- terminal grid or the host's. A line of the input is not a line of the
-- shadow document, and only a source map moves a position between the two
-- (§10.2), so the space is in the type.
--
-- 'Line' is abstract and has no 'Num' instance, as 'Offset' does not, and
-- every parameter here has a nominal role, so 'coerce' cannot move a
-- position into another space or unit (D30).
module Canopy.Units
  ( -- * Units, from tendril
    Unit (..),
    Offset,
    offset,
    fromOffset,

    -- * Spaces
    Space (..),
    Line,
    line,
    fromLine,

    -- * Positions
    Pos (..),
  )
where

import GHC.Records (HasField (..))
import Optics (A_Lens, LabelOptic (..), lens)
import Tendril.Text.Units (Offset, Unit (..), fromOffset, offset)

-- | Where a 'Line' is.
data Space
  = -- | The input being edited, in canopy's editor.
    Input
  | -- | The shadow document the language server is shown (§9.2).
    ShadowDoc
  | -- | The child's terminal: rows of its libghostty-vt grid.
    ChildGrid
  | -- | The host's terminal: rows of the screen canopy draws on.
    HostGrid
  deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | A line in @space@, counted from 0.
newtype Line (space :: Space) = Line Word
  deriving stock (Eq, Ord, Show)
  deriving newtype (NFData)

-- The space is the guarantee, so a coercion may not change it (D30).
type role Line nominal

-- | Line @n@. The space is the caller's claim, made once, where a line
-- number enters from outside (an LSP position, a terminal's row).
line :: Word -> Line space
line = Line

-- | The line number, for a caller that hands it to something outside.
fromLine :: Line space -> Word
fromLine (Line n) = n

-- | A place in @space@: a line, and an offset in unit @u@ along it. Read the
-- two as @p.line@ and @p.col@; update them with the labels @#line@ and
-- @#col@, which cannot change the space or the unit.
data Pos (space :: Space) (u :: Unit) = Pos (Line space) (Offset u)
  deriving stock (Eq, Ord, Show)

-- Nominal through 'Line' and 'Offset' already, but declared, so that the
-- guarantee does not rest on the fields' types (D30).
type role Pos nominal nominal

instance HasField "line" (Pos space u) (Line space) where
  getField (Pos l _) = l

instance HasField "col" (Pos space u) (Offset u) where
  getField (Pos _ c) = c

-- | Type-preserving: a new line is in the position's own space.
instance
  (k ~ A_Lens, a ~ Line space, b ~ Line space) =>
  LabelOptic "line" k (Pos space u) (Pos space u) a b
  where
  labelOptic = lens (\(Pos l _) -> l) (\(Pos _ c) l -> Pos l c)

-- | Type-preserving: a new column is in the position's own unit.
instance
  (k ~ A_Lens, a ~ Offset u, b ~ Offset u) =>
  LabelOptic "col" k (Pos space u) (Pos space u) a b
  where
  labelOptic = lens (\(Pos _ c) -> c) (\(Pos l _) c -> Pos l c)
