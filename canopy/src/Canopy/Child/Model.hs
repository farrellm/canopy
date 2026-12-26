{-# LANGUAGE DuplicateRecordFields #-}

-- | The child as plain values (DESIGN.md §6.1, §6.3): what the pure core
-- names and receives of it. A child is started from a 'Launch', named by a
-- 'ChildId', and reports what it does as 'ChildEvent's, which arrive
-- through the event queue rather than as the results of operations.
--
-- This is the child's pure model module: the core may import it, and no
-- other module of "Canopy.Child" (§2.6 rule 4). It holds no handle and does
-- no IO.
module Canopy.Child.Model
  ( -- * Starting
    Launch (..),
    SpawnError (..),
    ChildId (..),

    -- * What a child does
    ChildEvent (..),
    ChildFailure (..),
    Termios (..),
  )
where

import Foreign.C.Types (CInt)
import System.Posix.Process (ProcessStatus)

-- | What to start, and how: the program, its arguments, its whole
-- environment and its directory (§7.1). The arguments and the environment
-- are the bytes the child gets, since neither need be UTF-8. A literal of
-- them holds ASCII alone: any other character in one loses its high bits.
data Launch = Launch
  { -- | the program, searched for in canopy's @PATH@ when it has no slash
    program :: FilePath,
    -- | its arguments, after its name (which is the program)
    arguments :: [ByteString],
    -- | its whole environment: nothing is inherited that is not here
    environment :: [(ByteString, ByteString)],
    -- | its working directory
    directory :: FilePath,
    -- | whether it gets a side channel as fd 3, for a profile that submits
    -- on one (§7.5)
    sideChannel :: Bool
  }
  deriving stock (Eq, Show)

-- | Why a child could not be started: the errno of what failed, from opening
-- the terminal to the @exec@. A program that is not found and a directory
-- that does not exist are both @ENOENT@, which is why both are named.
data SpawnError = SpawnError
  { -- | the program
    program :: FilePath,
    -- | the directory it was to start in
    directory :: FilePath,
    -- | the errno
    errno :: CInt,
    -- | the errno's description (@strerror@)
    reason :: Text
  }
  deriving stock (Eq, Show)

-- | A child, as its interpreter named it when it started. Each start is a
-- new one, a restart included.
newtype ChildId = ChildId Int
  deriving stock (Eq, Ord, Show)

-- | What a child did, in the order it did it.
data ChildEvent
  = -- | bytes it wrote to its terminal
    Output ChildId ByteString
  | -- | its terminal's settings changed: read once when it starts, and
    -- after each read of its output, so a mode it set is seen with the
    -- output it wrote after (§6.2)
    TermiosChanged ChildId Termios
  | -- | something sent to it could not be (§6.3)
    Failed ChildId ChildFailure
  | -- | its terminal hung up and it exited, with its status, or 'Nothing'
    -- if the status was lost to another @waitpid@; the last event of a
    -- child, after which what is sent to it is dropped
    Ended ChildId (Maybe ProcessStatus)
  deriving stock (Eq, Show)

-- | Why something sent to a child was not.
data ChildFailure
  = -- | a submission for the side channel, to a child started without one
    NoChannel
  | -- | a write failed, with the error's description: @EPIPE@ once the
    -- child closed its side channel
    WriteFailed Text
  | -- | a read of its output failed, with the error's description; its
    -- terminal is then closed
    ReadFailed Text
  deriving stock (Eq, Show)

-- | The child's terminal settings that canopy reads (§6.2, §7.4). Strict, so
-- that settings kept or queued do not hold the @termios@ they were read from.
data Termios = Termios
  { -- | @ICANON@: the line discipline reads lines (a cooked child)
    canonical :: !Bool,
    -- | @ECHO@: the line discipline echoes what it receives
    echo :: !Bool,
    -- | @ECHONL@: it echoes a newline even without 'echo'
    echoNewline :: !Bool,
    -- | @ISIG@: 'interrupt' sends @SIGINT@
    signals :: !Bool,
    -- | @VINTR@, unless disabled
    interrupt :: !(Maybe Word8),
    -- | @VEOF@, unless disabled
    endOfFile :: !(Maybe Word8)
  }
  deriving stock (Eq, Show)
