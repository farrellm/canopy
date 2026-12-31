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

    -- * Output
    Piece (..),
    content,
    joined,
    plainText,
  )
where

import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8
import Optics (makeFieldLabelsNoPrefix)

-- $setup
-- >>> :set -XOverloadedStrings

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

-- | Whole rows of output, captured together as VT with their soft wraps
-- removed: styles, links, text and the line breaks between the rows, none
-- after the last.
data Piece = Piece
  { -- | the VT, which starts and ends in the plain style
    vt :: ByteString,
    -- | whether its last row was soft-wrapped, so that the line goes on in
    -- the next piece, if that 'continues'
    wraps :: Bool,
    -- | whether it starts where the piece before it ended, with nothing erased
    -- between them
    continues :: Bool
  }
  deriving stock (Eq, Show)

-- | One submission and its output.
data Block = Block
  { -- | what was submitted: an input, with the lines that later finished it.
    -- Empty for one the child started unasked and did not name
    input :: Text,
    -- | the output captured so far, in order. A long block is captured while
    -- it runs, a piece at a time, so it is kept in pieces: joining each to
    -- what came before would copy the whole block for each
    pieces :: Seq Piece,
    -- | how it ended; 'Nothing' while it runs
    status :: Maybe BlockStatus
  }
  deriving stock (Eq, Show)

makeFieldLabelsNoPrefix ''Block

-- | A block that has started, with no output yet.
newBlock :: Text -> Block
newBlock t = Block {input = t, pieces = mempty, status = Nothing}

-- | A block's output captured so far, whole: VT with its soft wraps removed
-- and no line break after its last line.
content :: Block -> ByteString
content b = joined b.pieces

-- | Pieces that were captured one after another, whole, as 'content' is.
joined :: Seq Piece -> ByteString
joined = BS.concat . go . toList
  where
    go = \case
      [] -> []
      [p] -> [p.vt]
      p : ps@(q : _) -> p.vt : ["\r\n" | not (p.wraps && q.continues)] <> go ps

-- | Captured VT as plain text: its styles and links dropped, and a move to
-- the right, which is how blank cells with a background are captured, as
-- spaces.
--
-- >>> plainText "\ESC[0m\ESC[1mbold\ESC[0m\ESC]8;;http://x\ESC\\ link\ESC]8;;\ESC\\\ESC[2Cend"
-- "bold link  end"
plainText :: ByteString -> Text
plainText = decodeUtf8 . BS.concat . go
  where
    go bs = case BS.break (== 0x1B) bs of
      (t, rest) | BS.null rest -> [t]
      (t, rest) -> t : escape (BS.drop 1 rest)
    escape bs = case BS8.uncons bs of
      Just ('[', params) ->
        let (ps, rest) = BS.span (\b -> b < 0x40 || b > 0x7E) params
            spaces = [BS8.replicate (maybe 1 fst (BS8.readInt ps)) ' ' | Just ('C', _) <- [BS8.uncons rest]]
         in spaces <> go (BS.drop 1 rest)
      -- An OSC, to its terminator: ST's backslash, or BEL.
      Just (']', osc) -> case BS.break (\b -> b == 0x1B || b == 0x07) osc of
        (_, end)
          | "\ESC\\" `BS.isPrefixOf` end -> go (BS.drop 2 end)
          | otherwise -> go (BS.drop 1 end)
      _ -> go (BS.drop 1 bs)
