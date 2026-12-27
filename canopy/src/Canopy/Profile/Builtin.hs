-- | The profiles canopy comes with (DESIGN.md §7.1, D8): Haskell values, so
-- they are type-checked with the program.
module Canopy.Profile.Builtin
  ( builtins,
    generic,
  )
where

import Canopy.Profile (Profile)
import Canopy.Profile.Builtin.Generic (generic)

-- | The profiles a command or a project can select, most specific first.
-- 'generic' is what is left when none is selected. Python's and ghci's come
-- with M3.9.
builtins :: [Profile]
builtins = []
