-- | @tendril-demo@'s pure parts and its history directory, apart from its
-- @Main@ so that @tendril-test@ can reach them (DESIGN.md §5.1, §11.1).
module Tendril.Demo
  ( Options (..),
    parse,
    usage,
    brackets,
    prepareHistory,
  )
where

import Control.Exception (IOException, try)
import Data.Text qualified as T
import System.Directory (createDirectoryIfMissing)
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory)
import Tendril qualified
import Tendril.Editor (Indent (..), Validity (..))
import Tendril.Text.Buffer (Buffer)

-- | What the command line asks for.
data Options = Options
  { -- | the history file; 'Nothing' for a history in memory only
    historyPath :: Maybe FilePath,
    -- | seconds between the timer's lines; 'Nothing' for no timer
    tick :: Maybe Int
  }
  deriving stock (Eq, Show)

-- | Read the command line over the defaults: the options, or the exit code
-- and what to print before exiting. @--help@ and @--version@ are answered
-- wherever they come, and a @--tick@ whose microseconds overflow an 'Int'
-- is refused.
parse :: Options -> [String] -> Either (ExitCode, Text) Options
parse opts = \case
  [] -> Right opts
  "--history" : path : rest -> parse opts {historyPath = Just path} rest
  "--no-history" : rest -> parse opts {historyPath = Nothing} rest
  "--tick" : n : rest
    | Just s <- readMaybe n,
      s > 0,
      s <= maxBound `div` 1_000_000 ->
        parse opts {tick = Just s} rest
  args
    | "--help" `elem` args -> Left (ExitSuccess, usage)
    | "--version" `elem` args -> Left (ExitSuccess, "tendril-demo " <> Tendril.version <> "\n")
    | otherwise -> Left (ExitFailure 2, usage)

-- | How to run it.
usage :: Text
usage =
  T.unlines
    [ "usage: tendril-demo [--history FILE | --no-history] [--tick SECONDS]",
      "",
      "A readline: Emacs keys, history (C-r searches it), completion of words",
      "from it (Tab) and hints of whole inputs (C-f or Right takes one).",
      "Enter goes on to a new line while a bracket is open or the line ends",
      "in a backslash. C-c clears the input; C-d on an empty input quits.",
      "",
      "  --history FILE   keep the history in FILE",
      "                   (default: $XDG_STATE_HOME/tendril/history)",
      "  --no-history     keep the history in memory only",
      "  --tick SECONDS   print a line every SECONDS while you type"
    ]

-- | Whether an input is whole: it is not while a bracket it opens is not
-- closed, or its last line ends in a backslash, and the next line is
-- indented by two columns for each bracket open. A closing bracket with no
-- opening one is left to whatever reads the input, so it closes nothing
-- opened after it. Brackets are counted wherever they are, quotes included.
brackets :: Buffer -> Validity
brackets b
  | open > 0 = Incomplete (Indent (T.replicate (2 * open) " "))
  | "\\" `T.isSuffixOf` t = Incomplete (Indent "")
  | otherwise = Complete
  where
    t = toText b
    open = foldl' (\n c -> max 0 (n + depth c)) 0 (toString t)
    depth c
      | c `elem` ("([{" :: String) = 1
      | c `elem` (")]}" :: String) = -1
      | otherwise = 0 :: Int

-- | Make the history file's directory: the history keeps an entry it cannot
-- save in memory only, and never makes directories. One that cannot be
-- made is left to the history to fail on, so it never ends the program.
prepareHistory :: FilePath -> IO ()
prepareHistory = void . try @IOException . createDirectoryIfMissing True . takeDirectory
