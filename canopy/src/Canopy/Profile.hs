-- | How to drive one REPL (DESIGN.md §7.1), and which profile a command or a
-- project selects. Everything else in canopy is generic.
--
-- A profile's fields come with the steps that use them: framing with its
-- second kind (M3.10), and the rest with syntax and semantics (M4, M5).
module Canopy.Profile
  ( -- * Profiles
    Profile (..),
    ProfileName (..),
    Detector (..),
    Setup (..),

    -- * Choosing one
    forCommand,
    forProject,
    isProgram,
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

-- | What is typed at a child's own prompt, once, to have it mark its prompts
-- (§7.2): after its line editor has the terminal and before it is sent any input.
-- What it writes meanwhile is shown only if no marked prompt follows.
data Setup = Setup
  { -- | the lines to type, of which the last has it mark its prompt
    typing :: NonEmpty Text,
    -- | how long the marked prompt may take to come after them, in
    -- microseconds
    within :: Int
  }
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
    -- | what is started, from the command canopy was given; 'Nothing' if that
    -- does not start this REPL, as @python script.py@ does not, and is run as
    -- any other program is
    launch :: Launch -> Maybe Launch,
    -- | how the child is made to mark its prompts, if it is not by how it is
    -- launched (§7.2)
    setup :: Maybe Setup,
    -- | why an input is not to be sent, for one that would break the framing
    -- (§7.2)
    refuse :: Text -> Maybe Text,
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
    runs = \case
      RunsProgram n -> isProgram n program
      HasFile _ -> False

-- | Whether the file's name is this program's, with or without a version.
--
-- >>> map (isProgram "python") ["/usr/bin/python3.14", "pythonista"]
-- [True,False]
isProgram :: Text -> FilePath -> Bool
isProgram n = maybe False (T.all (`T.elem` "0123456789.-")) . T.stripPrefix n . toText . takeFileName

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
