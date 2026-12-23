-- | Carrying out the core's commands (DESIGN.md §1.4, §6.1 C4), through the
-- effects, against the child's terminal emulator. What a command finds out
-- comes back as events, which the loop steps before the next it reads.
--
-- The child's terminal is region-tagged, so it lives here and never in the
-- model (D25). Like the loop, this asks for neither @IOE@ nor @Concurrent@.
module Canopy.App.Interpret
  ( command,
    gridSize,
  )
where

import Canopy.App.Command (Command (..))
import Canopy.App.Event (Event (..))
import Canopy.App.Host (Host, commit)
import Canopy.Child (Child)
import Canopy.Child qualified as Child
import Data.Ord (clamp)
import Effectful (Eff, (:>))
import Ghostty.Effectful (Ghostty)
import Ghostty.Effectful.Terminal (GridSize (..), Terminal, extent, feed, noCellPixels)
import Ghostty.Effectful.Terminal qualified as Terminal
import Tendril.Editor (Answer (..))
import Tendril.Effect (Completer, History, completions, recall, remember, suggestion)
import Tendril.Term.Input (Size (..))

-- | Carry out one command, on the child's terminal emulator, returning the
-- events it found out, in order.
command ::
  (Host :> es, Child :> es, Ghostty :> es, History :> es, Completer :> es) =>
  Terminal s ->
  Command ->
  Eff es [Event]
command t = \case
  SpawnChild l sz -> one . Spawned <$> Child.spawn l sz
  SendChild c bs -> [] <$ Child.send c bs
  InterruptChild c -> [] <$ Child.interrupt c
  ResizeChild c sz -> do
    Child.resize c sz
    case gridSize sz of
      Nothing -> pure []
      Just g -> one . Fed c <$> Terminal.resize t g noCellPixels
  FeedTerminal c bs -> one . Fed c <$> feed t bs
  CommitDocs ds -> [] <$ commit ds
  Remember e -> [] <$ remember e
  AskHistory q -> one . EditorAnswer . Recalled q <$> recall q
  -- The completer answers on the loop's thread until a slow one needs a
  -- thread of its own (M5.8).
  AskCompletions rev b at -> one . EditorAnswer . Completed rev <$> completions rev b at
  AskHint rev b -> one . EditorAnswer . Hinted rev <$> suggestion rev b

-- | The emulator's grid for a host of this size, if it has one: a size the
-- terminal does not say is 0, which a grid cannot be.
gridSize :: Size -> Maybe GridSize
gridSize sz = GridSize <$> dim sz.columns <*> dim sz.rows
  where
    dim = extent . fromIntegral . clamp (0, 0xFFFF)
