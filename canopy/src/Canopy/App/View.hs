-- | What the host shows (DESIGN.md §8.3): a pure function of the model.
-- Until M3.6 brings the running block's rows into it (@view :: Model ->
-- ChildFrame -> Surface@), the live region is the line editor alone.
module Canopy.App.View
  ( live,
  )
where

import Canopy.App.Model (ChildState (..), Model (..), Settings (..))
import Tendril.Editor.View (view)
import Tendril.Render.Doc (Doc)

-- | The live region: the editor, while the session runs; nothing once it
-- is over.
live :: Model -> Maybe Doc
live m
  | m.done = Nothing
  | otherwise = case m.child of
      Exited _ -> Nothing
      Starting _ -> shown
      Ready _ -> shown
      Busy _ _ -> shown
      Continuing _ -> shown
  where
    shown = Just (view m.settings.widthMode m.settings.plugins m.settings.theme m.editor)
