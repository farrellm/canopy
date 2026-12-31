-- | How to drive one REPL (DESIGN.md §7.1), and which profile a command or a
-- project selects. Everything else in canopy is generic.
--
-- A profile's fields come with the steps that use them: framing with its
-- second kind (M3.10), setup (M3.9), and the rest with syntax and semantics (M4, M5).
module Canopy.Profile
  ( -- * Profiles
    Profile (..),
    ProfileName (..),
    Detector (..),

    -- * Choosing one
    forCommand,
    forProject,
  )
where

import Canopy.Child.Model (Launch)
import Canopy.Session.Block (BlockStatus)
import Canopy.Session.Echo (EchoPolicy)
import Canopy.Session.Submit (SubmitStyle)
import Data.Text qualified as T
import System.FilePath (takeFileName)

-- | A profile's name, as a user writes it.
newtype ProfileName = ProfileName Text
  deriving stock (Eq, Ord, Show)

-- | What selects a profile.
data Detector
  = -- | the command runs this program: its file name is this, with or without
    -- a version after it (@python@ is also @python3@ and @python3.14@)
    RunsProgram Text
  | -- | the project has a file of this name, or with this ending if it starts
    -- with @*@, which stands for at least one character (@*.cabal@ is not
    -- cabal's own @~/.cabal@)
    HasFile Text
  deriving stock (Eq, Show)

-- | How to drive one REPL.
data Profile = Profile
  { -- | its name
    name :: ProfileName,
    -- | what selects it; any one is enough
    detect :: [Detector],
    -- | the program and arguments started when canopy is given no command and
    -- the project selects the profile; 'Nothing' if it needs a command
    command :: Maybe (FilePath, [ByteString]),
    -- | what is started, from the command canopy was given
    launch :: Launch -> Launch,
    -- | how an input is sent (§7.5)
    submit :: SubmitStyle,
    -- | how the child echoes one (§7.4)
    echoes :: EchoPolicy,
    -- | how a block ended, from its output as plain text, for a child whose
    -- marks do not say (D32); 'Nothing' leaves it
    -- 'Canopy.Session.Block.Unknown'
    recognise :: Maybe (Text -> BlockStatus)
  }

-- | The first profile that a program selects.
forCommand :: [Profile] -> FilePath -> Maybe Profile
forCommand ps program = find (any runs . (.detect)) ps
  where
    file = toText (takeFileName program)
    runs = \case
      RunsProgram n -> maybe False (T.all (`T.elem` "0123456789.-")) (T.stripPrefix n file)
      HasFile _ -> False

-- | The profile that a project selects, and the command it starts, given the
-- names in the working directory and then in each directory above it. The
-- nearest directory with a match decides, and in it the first profile.
forProject :: [Profile] -> [[FilePath]] -> Maybe (Profile, (FilePath, [ByteString]))
forProject ps dirs = listToMaybe [(p, c) | files <- dirs, p <- ps, any (hasIn files) p.detect, Just c <- [p.command]]
  where
    hasIn files = \case
      RunsProgram _ -> False
      HasFile pat -> any (matches pat . toText) files
    matches pat file = case T.stripPrefix "*" pat of
      Nothing -> pat == file
      Just end -> maybe False (not . T.null) (T.stripSuffix end file)
