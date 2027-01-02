-- | The command line (DESIGN.md §6.1 C4): what @canopy@'s @Main@ runs.
--
-- > canopy [--] PROGRAM [ARGUMENT…]   run PROGRAM as the REPL
-- > canopy                            run the REPL of the project here
-- > canopy --version                  each component's version
--
-- The child gets canopy's whole environment and working directory. The program
-- selects the profile that drives it (§7.1); one that none knows runs as the
-- generic one, and is at a prompt when it marks one with OSC 133. So does a
-- command of such a program that starts no REPL (@python3 script.py@). With no
-- program, the files here and in the directories above select the profile, and
-- it says what to run.
module Canopy.Cli
  ( main,
    Action (..),
    parseArgs,
  )
where

import Canopy (components)
import Canopy.App.Model (ChildState (..), ExitStatus (..), Model (..))
import Canopy.App.Run (runSession, session)
import Canopy.Child.Model (Launch (..))
import Canopy.Profile (Profile (..), forCommand, forProject)
import Canopy.Profile.Builtin (builtins, generic)
import Control.Exception (IOException, try)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8
import Effectful (runEff)
import GHC.IO.Encoding (mkTextEncoding, setFileSystemEncoding)
import System.Directory (getCurrentDirectory, listDirectory)
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory)
import System.IO (hPutStrLn)
import System.Posix.Env.ByteString qualified as Raw
import System.Posix.Internals (peekFilePath)
import System.Posix.Process qualified as Process

-- | What the command line asks for.
data Action
  = -- | run this program with these arguments
    Run ByteString [ByteString]
  | -- | run what the project's profile does
    RunProject
  | -- | print each component's version
    Version
  | -- | print how to use canopy, and fail
    Usage
  deriving stock (Eq, Show)

-- | Read the command line, as the bytes canopy was given.
--
-- >>> parseArgs ["python3", "-q"]
-- Run "python3" ["-q"]
-- >>> parseArgs ["--", "--version"]
-- Run "--version" []
-- >>> parseArgs []
-- RunProject
parseArgs :: [ByteString] -> Action
parseArgs = \case
  [] -> RunProject
  ["--version"] -> Version
  "--" : p : as -> Run p as
  p : as | not ("-" `BS.isPrefixOf` p) -> Run p as
  _ -> Usage

-- | Run @canopy@ with the process's arguments, and exit as the child did.
-- The child gets canopy's own arguments and environment as raw bytes
-- (§6.3). Paths are read as UTF-8 whatever the locale, and keep any byte
-- that is not.
main :: IO ()
main = do
  mkTextEncoding "UTF-8//ROUNDTRIP" >>= setFileSystemEncoding
  Raw.getArgs >>= \args -> case parseArgs args of
    Version -> do
      cs <- runEff components
      for_ cs $ \(name, v) -> putTextLn (name <> " " <> v)
    Usage -> usage
    Run p as -> do
      prog <- BS.useAsCString p peekFilePath
      run (fromMaybe generic (forCommand builtins prog)) prog as
    RunProject -> do
      dir <- getCurrentDirectory
      dirs <- traverse names (upwards dir)
      case forProject builtins dirs of
        Just (p, (prog, as)) -> run p prog as
        Nothing -> hPutStrLn stderr "canopy: no REPL is known for this directory; name a program" >> usage
  where
    -- A directory that cannot be read selects nothing.
    names d = fromRight [] <$> try @IOException (listDirectory d)
    upwards d = let up = takeDirectory d in d : if up == d then [] else upwards up
    usage = do
      hPutStrLn stderr "usage: canopy [--] PROGRAM [ARGUMENT...]\n       canopy\n       canopy --version"
      exitWith (ExitFailure 2)

-- | Run a session of the program with these arguments, driven by the profile,
-- and exit as the child did.
run :: Profile -> FilePath -> [ByteString] -> IO ()
run p prog as = do
  env <- map variable <$> Raw.getEnvironmentPrim
  dir <- getCurrentDirectory
  let asked = Launch {program = prog, arguments = as, environment = env, directory = dir, sideChannel = False}
  runSession (maybe (session generic asked) (session p) (p.launch asked)) >>= \case
    Left mismatch -> do
      hPutStrLn stderr ("canopy: " <> show mismatch)
      exitWith (ExitFailure 1)
    Right m -> exitWith (exitCodeOf m)

-- | An entry of the environment, as its name and value. One with no @=@ is a
-- name with an empty value (unix's own @getEnvironment@ fails on it).
variable :: ByteString -> (ByteString, ByteString)
variable = second (BS.drop 1) . BS8.break (== '=')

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
  Exiting _ _ -> ExitSuccess
  Ready _ -> ExitSuccess
  Busy _ _ -> ExitSuccess
  Continuing _ -> ExitSuccess
