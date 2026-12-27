{-# LANGUAGE StrictData #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE UndecidableInstances #-}

-- | A block: one submission and the output it produced (DESIGN.md §0.3,
-- §7.3). Its content is captured from the child's terminal, so it holds no
-- reference to that terminal, and nothing the child does later changes it
-- (D23).
module Canopy.Session.Block
  ( BlockId (..),
    BlockStatus (..),
    Block (..),
    newBlock,
  )
where

import Optics (makeFieldLabelsNoPrefix)

-- | A block's name: its place in the session, from 0.
newtype BlockId = BlockId Int
  deriving stock (Eq, Ord, Show)

-- | How a block ended (D32).
data BlockStatus
  = -- | the child, or its profile's recogniser, said it succeeded
    Succeeded
  | -- | either said it failed
    Failed
  | -- | neither said; what ranks or replays blocks takes it as a success
    Unknown
  deriving stock (Eq, Show)

-- | One submission and its output.
data Block = Block
  { -- | what was submitted: an input, with the lines that later finished it.
    -- Empty for one the child started unasked and did not name
    input :: Text,
    -- | the output captured so far, as VT with its soft wraps removed and no
    -- line break after its last line
    content :: ByteString,
    -- | how it ended; 'Nothing' while it runs
    status :: Maybe BlockStatus
  }
  deriving stock (Eq, Show)

makeFieldLabelsNoPrefix ''Block

-- | A block that has started, with no output yet.
newBlock :: Text -> Block
newBlock t = Block {input = t, content = "", status = Nothing}
