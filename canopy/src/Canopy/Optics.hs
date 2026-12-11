-- | Optics over @effectful@'s static local state (DESIGN.md §2.7).
--
-- @Optics.State@ is written for mtl's @MonadState@, which the house does not
-- use. These are its operators, and a 'zoomMaybe', for
-- "Effectful.State.Static.Local": read with 'use', write with '.=' and '%=',
-- and run an action on a part that may be absent with 'zoomMaybe'.
--
-- Effectful's @State s :> es@ has no functional dependency, as mtl's
-- @MonadState s m@ has, so nothing in the row says what @s@ is, and a label
-- (@#count@) cannot say it either (D48). Each operation takes the state's
-- type as its first type argument, so a call names it where the optic does
-- not:
--
-- > use @Model #count
-- > (.=) @Model #count 0
-- > zoomMaybe @Model (#child % #_Ready) …
--
-- An optic whose type is already known (a named @Lens' Model a@) needs no
-- application.
module Canopy.Optics
  ( use,
    (.=),
    (%=),
    zoomMaybe,
  )
where

import Effectful (Eff, (:>))
import Effectful.State.Static.Local (State, get, gets, modify, runState)
import Optics (A_Getter, A_Setter, An_AffineTraversal, Is, Optic, Optic', castOptic, over, preview, set, view)

infix 4 .=, %=

-- | What the optic sees in the state.
use :: forall s k is a es. (Is k A_Getter, State s :> es) => Optic' k is s a -> Eff es a
use o = gets (view o)

-- | Set what the optic focuses on in the state.
(.=) :: forall s k is a b es. (Is k A_Setter, State s :> es) => Optic k is s s a b -> b -> Eff es ()
o .= b = modify (set o b)

-- | Apply a function to what the optic focuses on in the state.
(%=) :: forall s k is a b es. (Is k A_Setter, State s :> es) => Optic k is s s a b -> (a -> b) -> Eff es ()
o %= f = modify (over o f)

-- | Run an action with the optic's target as its state, if the state has
-- one, and write what the action leaves back; 'Nothing', and the action not
-- run, if it has none. The model's states are constructors that carry what
-- each needs (§6.4), so an action on what only one state has goes through
-- that constructor's prism, as @zoomMaybe (#child % #_Ready) …@.
--
-- The write-back goes into the state as the action left it: a change the
-- action made to the whole state is kept, and if that change removed the
-- target, the part is dropped.
zoomMaybe ::
  forall s k is a r es.
  (Is k An_AffineTraversal, State s :> es) =>
  Optic' k is s a ->
  Eff (State a : es) r ->
  Eff es (Maybe r)
zoomMaybe o act =
  get >>= \s -> case preview t s of
    Nothing -> pure Nothing
    Just a -> do
      (r, a') <- runState a act
      modify (set t a')
      pure (Just r)
  where
    -- 'Is' is not transitive, so the optic is cast once to the kind that
    -- both previews and sets.
    t = castOptic @An_AffineTraversal o
