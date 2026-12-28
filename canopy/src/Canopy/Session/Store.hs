{-# LANGUAGE StrictData #-}

-- | The session's blocks, in the order they started: the transcript
-- (DESIGN.md §7.3, D23). It grows with the session. An operation on a block
-- the store does not have changes nothing.
module Canopy.Session.Store
  ( Store,
    noBlocks,

    -- * Reading
    blocks,

    -- * Recording
    open,
    continue,
    append,
    finish,
  )
where

import Canopy.Session.Block (Block (..), BlockId (..), BlockStatus, newBlock)
import Data.Sequence qualified as Seq
import Optics ((%~), (?~))

-- | The blocks. A 'BlockId' is its block's index.
newtype Store = Store (Seq Block)
  deriving stock (Eq, Show)

-- | No blocks yet.
noBlocks :: Store
noBlocks = Store mempty

-- | Every block, oldest first.
blocks :: Store -> Seq Block
blocks (Store bs) = bs

-- | Start a block with this input.
open :: Text -> Store -> (BlockId, Store)
open t (Store bs) = (BlockId (Seq.length bs), Store (bs Seq.|> newBlock t))

-- | Add to a block's input what was submitted at a continuation prompt.
continue :: BlockId -> Text -> Store -> Store
continue b t = adjust b (#input %~ (<> "\n" <> t))

-- | Add output captured for a block.
append :: BlockId -> ByteString -> Store -> Store
append b bs = adjust b (#content %~ (<> bs))

-- | Say how a block ended. The status is forced: one a recogniser is still to
-- work out would keep the whole plain text it reads.
finish :: BlockId -> BlockStatus -> Store -> Store
finish b !st = adjust b (#status ?~ st)

adjust :: BlockId -> (Block -> Block) -> Store -> Store
adjust (BlockId i) f (Store bs) = Store (Seq.adjust' f i bs)
