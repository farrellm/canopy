-- | @tendril-demo@'s pure parts, apart from its
-- @Main@ so that @tendril-test@ can reach them (DESIGN.md §5.1, §11.1).
module Tendril.Demo
  ( Options (..),
    parse,
    usage,
    brackets,
    echo,
  )
where

import Data.Text qualified as T
import System.Exit (ExitCode (..))
import Tendril qualified
import Tendril.Editor (Indent (..), Validity (..))
import Tendril.Render.Doc (Doc, doc, styled)
import Tendril.Render.Style (Style (..), plain)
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
-- wherever an option may come; an option's argument is taken as it is, so
-- @--history --help@ names a file @--help@. A @--tick@ whose microseconds
-- overflow an 'Int' is refused.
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
      "Enter goes on to a new line while a bracket outside quotes is open or",
      "the line ends in a backslash. C-c clears the input; C-d on an empty",
      "input quits.",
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
-- opened after it.
--
-- Brackets in a string or a character literal are not counted. A string is
-- double-quoted, its backslash escaping the next character, and ends at its
-- closing quote or its line's end; a character literal is one character, or
-- an escape, between single quotes (@'('@, @'\\''@), so a quote that is a
-- prime (@f' (x@) starts nothing.
brackets :: Buffer -> Validity
brackets b
  | open > 0 = Incomplete (Indent (T.replicate (2 * open) " "))
  | "\\" `T.isSuffixOf` t = Incomplete (Indent "")
  | otherwise = Complete
  where
    t = toText b
    open = count 0 (toString t)
    count :: Int -> String -> Int
    count n = \case
      [] -> n
      '"' : cs -> count n (string cs)
      '\'' : '\\' : _ : '\'' : cs -> count n cs
      '\'' : c : '\'' : cs | c /= '\\' -> count n cs
      c : cs -> count (max 0 (n + depth c)) cs
    -- The rest of the input after a string's opening quote.
    string = \case
      '\\' : c : cs | c /= '\n' -> string cs
      '"' : cs -> cs
      cs@('\n' : _) -> cs
      _ : cs -> string cs
      [] -> []
    depth c
      | c `elem` ("([{" :: String) = 1
      | c `elem` (")]}" :: String) = -1
      | otherwise = 0

-- | An input printed back, below where it was read, as its prompt's
-- @afterSubmit@: in the same write as the input, so the timer's lines never
-- come between them (D46). An empty input prints nothing, as a shell does.
echo :: Text -> Maybe Doc
echo t
  | T.null t = Nothing
  | otherwise = Just (doc [styled plain {faint = True} ("=> " <> l) | l <- T.splitOn "\n" t])
