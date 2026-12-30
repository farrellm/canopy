{-# LANGUAGE StrictData #-}

-- | The session's blocks, in the order they started: the transcript
-- (DESIGN.md §7.3, D23). It grows with the session. An operation on a block
-- the store does not have changes nothing.
module Canopy.Session.Store
  ( Store,
    noBlocks,

    -- * Reading
    blocks,
    block,

    -- * Recording
    open,
    continue,
    append,
    restart,
    finish,
  )
where

import Canopy.Session.Block (Block (..), BlockId (..), BlockStatus, Piece, newBlock)
import Data.Sequence qualified as Seq
import Optics ((%~), (.~), (?~))

-- | The blocks. A 'BlockId' is its block's index.
newtype Store = Store (Seq Block)
  deriving stock (Eq, Show)

-- | No blocks yet.
noBlocks :: Store
noBlocks = Store mempty

-- | Every block, oldest first.
blocks :: Store -> Seq Block
blocks (Store bs) = bs

-- | A block, if the store has it.
block :: BlockId -> Store -> Maybe Block
block (BlockId i) (Store bs) = Seq.lookup i bs

-- | Start a block with this input.
open :: Text -> Store -> (BlockId, Store)
open t (Store bs) = (BlockId (Seq.length bs), Store (bs Seq.|> newBlock t))

-- | Add to a block's input what was submitted at a continuation prompt.
continue :: BlockId -> Text -> Store -> Store
continue b t = adjust b (#input %~ (<> "\n" <> t))

-- | Add output captured for a block.
append :: BlockId -> Piece -> Store -> Store
append b p = adjust b (#pieces %~ (Seq.|> p))

-- | Drop a block's output so far, which was the echo of its input.
restart :: BlockId -> Store -> Store
restart b = adjust b (#pieces .~ mempty)

-- | Say how a block ended. The status is forced: one a recogniser is still to
-- work out would keep the whole plain text it reads.
finish :: BlockId -> BlockStatus -> Store -> Store
finish b !st = adjust b (#status ?~ st)

adjust :: BlockId -> (Block -> Block) -> Store -> Store
adjust (BlockId i) f (Store bs) = Store (Seq.adjust' f i bs)
