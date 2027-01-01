-- | The profiles canopy comes with (DESIGN.md §7.1, D8): Haskell values, so
-- they are type-checked with the program.
module Canopy.Profile.Builtin
  ( builtins,
    generic,
    ghci,
    python,
  )
where

import Canopy.Profile (Profile)
import Canopy.Profile.Builtin.Generic (generic)
import Canopy.Profile.Builtin.Ghci (ghci)
import Canopy.Profile.Builtin.Python (python)

-- | The profiles a command or a project can select, most specific first.
-- 'generic' is what is left when none is selected.
builtins :: [Profile]
builtins = [ghci, python]
