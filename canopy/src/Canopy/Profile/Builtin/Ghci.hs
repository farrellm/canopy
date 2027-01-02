-- | GHC's REPL (DESIGN.md §7.2): @ghci@ itself, and what starts it in a
-- project, @cabal repl@ and @stack ghci@.
--
-- Its prompts mark their start and end once it is told to, which is typed at
-- its own first prompt. It does not mark its output, whose start is the end of
-- its line editor's echo (§7.4).
module Canopy.Profile.Builtin.Ghci
  ( ghci,
  )
where

import Canopy.Child.Model (Launch (..))
import Canopy.Profile (Detector (..), Profile (..), ProfileName (..), Setup (..), isProgram)
import Canopy.Session.Block (BlockStatus (..))
import Canopy.Session.Echo (EchoPolicy (..))
import Canopy.Session.Submit (SubmitStyle (..))
import Data.ByteString qualified as BS
import Data.Char (isDigit)
import Data.Text qualified as T
import Tendril.Render.Layout (tabStop)

-- | ghci, alone or in a cabal project.
ghci :: Profile
ghci =
  Profile
    { name = ProfileName "ghci",
      detect = map RunsProgram ["ghci", "cabal", "stack", "ghc"] <> map HasFile ["cabal.project", "*.cabal"],
      command = Just ("cabal", ["repl"]),
      launch = \l -> l <$ guard (startsGhci l),
      setup = Just Setup {typing = promptMarks, within = 10_000_000},
      refuse = refused,
      submit = Custom styled,
      echoes = ChildEditorEchoes Nothing,
      recognise = Just (\out -> if failed out then Failed else Succeeded)
    }

-- | Whether the command is one that starts ghci: @cabal build@ is not. The
-- subcommand is the first argument that is no option, so an option before it
-- that takes the next argument hides it, and the program is run as any other.
-- Nor is @ghci -e@, whose expression may itself read keys.
startsGhci :: Launch -> Bool
startsGhci l
  | isProgram "cabal" l.program = subcommand `elem` map Just ["repl", "v2-repl", "new-repl"]
  | isProgram "stack" l.program = subcommand `elem` map Just ["ghci", "repl"]
  | isProgram "ghc" l.program = "--interactive" `elem` l.arguments
  | otherwise = not (any (`elem` ["-e", "--version", "-V", "--numeric-version", "--info", "--help", "-?"]) l.arguments)
  where
    subcommand = find (not . BS.isPrefixOf "-") l.arguments

-- | The prompts, with their marks around their text. A control sequence that
-- ends in STX takes no column of the prompt, as haskeline counts them, and STX
-- is not written. The primary one is last: its first mark says that the
-- child has read both.
promptMarks :: NonEmpty Text
promptMarks =
  ":set prompt-cont \"\\ESC]133;A;k=s\\a\\STXghci| \\ESC]133;B\\a\\STX\""
    :| [":set prompt \"\\ESC]133;A\\a\\STXghci> \\ESC]133;B\\a\\STX\""]

-- | Setting a prompt, or unsetting it, would take the marks out of it. Each line
-- is looked at, since commands are sent a line at a time.
refused :: Text -> Maybe Text
refused t = "it would take away the prompt that canopy finds this REPL's output by" <$ guard (any (setsPrompt . words) (lines t))
  where
    -- ghci takes a command by the start of its name; @:s@ is another.
    setsPrompt = \case
      cmd : options@(option : _)
        | cmd `elem` [":set", ":se"] -> isPrompt option
        -- This one takes several.
        | cmd `elem` [":unset", ":unse", ":uns"] -> any isPrompt options
      _ -> False
    isPrompt = T.isPrefixOf "prompt"

-- | An input of several lines is one for ghci between @:{@ and @:}@, unless it
-- has those itself, which do not nest, or is commands, of which ghci takes one a
-- line. Commands that come before the rest are not put between them.
--
-- A tab asks haskeline for completions, so the blanks up to the next multiple
-- of eight columns, which it stands for in Haskell, are sent for it.
styled :: Text -> (SubmitStyle, Text)
styled t
  | ":{" `elem` map T.strip ls || null rest = (Lines, T.intercalate "\n" ls)
  | all blank commands = (Wrapped ":{" ":}", T.intercalate "\n" ls)
  | otherwise = (Lines, T.intercalate "\n" (commands <> between))
  where
    ls = map untabbed (T.splitOn "\n" t)
    (commands, rest) = span (\l -> blank l || ":" `T.isPrefixOf` T.stripStart l) ls
    between = case rest of
      [_] -> rest
      _ -> ":{" : rest <> [":}"]
    blank = T.null . T.strip

-- | A line with blanks for its tabs.
untabbed :: Text -> Text
untabbed l = case T.splitOn "\t" l of
  [] -> l
  p : ps -> foldl' (\done part -> done <> T.replicate (tabStop (T.length done)) " " <> part) p ps

-- | Whether ghci's output, as plain text, says that the input failed: an
-- exception that nothing caught, or an error of the compiler's, which has a
-- place before it.
failed :: Text -> Bool
failed = any (\l -> "*** Exception: " `T.isPrefixOf` l || placed l) . lines
  where
    placed l = case T.breakOn ": error:" l of
      (place, rest) -> not (T.null rest) && (place == "<no location info>" || T.isInfixOf ":" place && maybe False (endsPlace . snd) (T.unsnoc place))
    endsPlace c = isDigit c || c == ')'
