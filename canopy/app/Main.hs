-- | The @canopy@ executable: "Canopy.Cli" alone, since lint trusts no
-- @Main@ with anything (DESIGN.md §2.6).
module Main (main) where

import Canopy.Cli qualified

main :: IO ()
main = Canopy.Cli.main
