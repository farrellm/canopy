{-# LANGUAGE RequiredTypeArguments #-}

-- | Optics over @effectful@'s static local state (DESIGN.md §2.7).
--
-- @Optics.State@ is written for mtl's @MonadState@, which the house does not
-- use. These are its operators, and a 'zoomMaybe', for
-- "Effectful.State.Static.Local": read with 'use', write with '.=' and '%=',
-- and run an action on a part that may be absent with 'zoomMaybe'.
--
-- Effectful's @State s :> es@ has no functional dependency, as mtl's
-- @MonadState s m@ has, so a label (@#count@) alone does not say what @s@ is.
-- @canopy@ compiles with @effectful-plugin@, which takes @s@ from the row
-- when exactly one @State@ there fits what the call asks of it (D48):
--
-- > use #count
-- > #count .= 0
--
-- 'zoomMaybe' puts a second @State@ in its action's row. The plugin can
-- choose between the two wrongly while the part's type is still unknown,
-- since a label's type is solved after it runs, so 'zoomMaybe' takes the
-- state's type as a required argument, @zoomMaybe (type Model)@, and in its
-- action every operation names its state: @get \@Int@, @use \@Model #count@.
-- Each operation here takes the state's type as its first type argument for
-- that.
module Canopy.Optics
  ( use,
    (.=),
    (%=),
    zoomMaybe,
  )
where

import Effectful (Eff, (:>))
import Effectful.State.Static.Local (State, gets, modify, runState)
import Optics (A_Getter, A_Setter, An_AffineTraversal, Is, Optic, Optic', castOptic, over, preview, set, view)

infix 4 .=, %=

-- | What the optic sees in the state.
use :: forall s k is a es. (Is k A_Getter, State s :> es) => Optic' k is s a -> Eff es a
use o = gets (view o)
{-# INLINE use #-}

-- | Set what the optic focuses on in the state.
(.=) :: forall s k is a b es. (Is k A_Setter, State s :> es) => Optic k is s s a b -> b -> Eff es ()
o .= b = modify (set o b)
{-# INLINE (.=) #-}

-- | Apply a function to what the optic focuses on in the state.
(%=) :: forall s k is a b es. (Is k A_Setter, State s :> es) => Optic k is s s a b -> (a -> b) -> Eff es ()
o %= f = modify (over o f)
{-# INLINE (%=) #-}

-- | Run an action with the optic's target as its state, if the state has
-- one, and write what the action leaves back; 'Nothing', and the action not
-- run, if it has none. The model's states are constructors that carry what
-- each needs (§6.4), so an action on what only one state has goes through
-- that constructor's prism:
--
-- > zoomMaybe (type Model) (#child % #_Ready) $ do
-- >   info <- get @PromptInfo
-- >   …
--
-- The state's type comes first, and is required (D48): the action's row
-- holds two @State@s, and @effectful-plugin@, left to infer the outer one,
-- can give the inner operations the outer state. With it named, an
-- operation in the action that does not name its own state either finds
-- one state that fits or fails to compile. (@type@ is needed where the
-- type's name is also a constructor's, under @ExplicitNamespaces@.)
--
-- The write-back goes into the state as the action left it: a change the
-- action made to the whole state is kept, and if that change removed the
-- target, the part is dropped. A change the action made through the whole
-- state to the target itself is not kept: the part the action leaves is
-- written over it.
zoomMaybe ::
  forall s ->
  forall k is a r es.
  (Is k An_AffineTraversal, State s :> es) =>
  Optic' k is s a ->
  Eff (State a : es) r ->
  Eff es (Maybe r)
zoomMaybe _ o act = do
  target <- gets (preview t)
  forM target $ \a -> do
    (r, a') <- runState a act
    modify (set t a')
    pure r
  where
    -- 'Is' is not transitive, so the optic is cast once to the kind that
    -- both previews and sets.
    t = castOptic @An_AffineTraversal o
