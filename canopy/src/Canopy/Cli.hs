-- | The command line (DESIGN.md §6.1 C4): what @canopy@'s @Main@ runs.
--
-- > canopy [--] PROGRAM [ARGUMENT…]   run PROGRAM as the REPL
-- > canopy --version                  each component's version
--
-- The child gets canopy's whole environment and working directory. Until
-- M3.5 there are no profiles: any program runs as the generic one, and is
-- at a prompt when it marks one with OSC 133.
module Canopy.Cli
  ( main,
    Action (..),
    parseArgs,
    exitCodeOf,
  )
where

import Canopy (components)
import Canopy.App.Model (ChildState (..), ExitStatus (..), Model (..))
import Canopy.App.Run (runSession, session)
import Canopy.Child.Model (Launch (..))
import Effectful (runEff)
import GHC.IO.Encoding (mkTextEncoding, setFileSystemEncoding)
import System.Directory (getCurrentDirectory)
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..))
import System.IO (hPutStrLn)
import System.Posix.Process qualified as Process

-- | What the command line asks for.
data Action
  = -- | run this program with these arguments
    Run FilePath [Text]
  | -- | print each component's version
    Version
  | -- | print how to use canopy, and fail
    Usage
  deriving stock (Eq, Show)

-- | Read the command line.
--
-- >>> parseArgs ["python3", "-q"]
-- Run "python3" ["-q"]
-- >>> parseArgs ["--", "--version"]
-- Run "--version" []
-- >>> parseArgs []
-- Usage
parseArgs :: [String] -> Action
parseArgs = \case
  ["--version"] -> Version
  "--" : p : as -> Run p (map toText as)
  p : as | not ("-" `isPrefixOf` p) -> Run p (map toText as)
  _ -> Usage

-- | Run @canopy@ with the process's arguments, and exit as the child did.
-- The arguments, the environment and paths are read as UTF-8 whatever the
-- locale, as the child is given them: read as the C locale's ASCII, every
-- other character would be lost.
main :: IO ()
main = do
  mkTextEncoding "UTF-8//ROUNDTRIP" >>= setFileSystemEncoding
  getArgs >>= \args -> case parseArgs args of
    Version -> do
      cs <- runEff components
      for_ cs $ \(name, v) -> putTextLn (name <> " " <> v)
    Usage -> do
      hPutStrLn stderr "usage: canopy [--] PROGRAM [ARGUMENT...]\n       canopy --version"
      exitWith (ExitFailure 2)
    Run p as -> do
      env <- getEnvironment
      dir <- getCurrentDirectory
      let l = Launch {program = p, arguments = as, environment = map (bimap toText toText) env, directory = dir, sideChannel = False}
      runSession (session l) >>= \case
        Left mismatch -> do
          hPutStrLn stderr ("canopy: " <> show mismatch)
          exitWith (ExitFailure 1)
        Right m -> exitWith (exitCodeOf m)

-- | How canopy exits after a session: as its child did, as a shell reports
-- it (128 and the signal's number for one killed by a signal), or 127 for a
-- child that never started.
exitCodeOf :: Model -> ExitCode
exitCodeOf m = case m.child of
  Exited (NeverStarted _) -> ExitFailure 127
  Exited (ExitedWith (Just (Process.Exited code))) -> code
  Exited (ExitedWith (Just (Process.Terminated sig _))) -> ExitFailure (128 + fromIntegral sig)
  Exited (ExitedWith (Just (Process.Stopped sig))) -> ExitFailure (128 + fromIntegral sig)
  Exited (ExitedWith Nothing) -> ExitFailure 1
  Starting _ -> ExitSuccess
  Ready _ -> ExitSuccess
  Busy _ _ -> ExitSuccess
