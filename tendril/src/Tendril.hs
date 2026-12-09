-- | A readline-style line editor (DESIGN.md §5).
--
-- The editor is "Tendril.Editor"'s pure @step@, drawn by
-- "Tendril.Editor.View"'s @view@; "Tendril.Run"'s @runLineEditor@ drives it on
-- the terminal, answering its requests through "Tendril.Effect"'s effects.
-- @tendril-demo@ is a readline built on them.
module Tendril (version) where

import Data.Version (showVersion)
import Paths_tendril qualified

-- | This package's version.
--
-- >>> version
-- "0.1.0.0"
version :: Text
version = toText (showVersion Paths_tendril.version)
