-- | The profile of a REPL canopy knows nothing about (DESIGN.md §7.1): it is
-- started as the command says, and framed by the OSC 133 marks it sends.
module Canopy.Profile.Builtin.Generic
  ( generic,
  )
where

import Canopy.Profile (Profile (..), ProfileName (..))
import Canopy.Session.Echo (EchoPolicy (..))
import Canopy.Session.Submit (SubmitStyle (..))

-- | Any program. Nothing selects it: it is used when no other profile is.
generic :: Profile
generic =
  Profile
    { name = ProfileName "generic",
      detect = [],
      command = Nothing,
      launch = id,
      submit = Bracketed,
      echoes = ChildEditorEchoes Nothing,
      recognise = Nothing
    }
