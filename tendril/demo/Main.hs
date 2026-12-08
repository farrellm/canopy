-- | @tendril-demo@: tendril as a standalone readline (DESIGN.md §5.1). It
-- reads inputs with the Emacs keymap, keeps their history in a file,
-- completes words and hints whole inputs from that history, and prints each
-- input it reads back above the next one. With @--tick@ a timer prints a
-- line above the input while it is being edited, to show output arriving
-- while the user types (§5.8's 'Tendril.Effect.commit').
--
-- An input whose brackets are not closed, or whose last line ends in a
-- backslash, goes on to a new line on Enter; M-Enter, S-Enter and C-j
-- always do. C-c throws the input away and C-d on an empty input ends the
-- program.
module Main (main) where

import Control.Concurrent (forkIO, killThread, threadDelay)
import Data.Text qualified as T
import Effectful (Eff, IOE, Limit (..), Persistence (..), UnliftStrategy (..), runEff, withEffToIO, (:>))
import Effectful.Exception (bracket)
import System.Directory (XdgDirectory (..), createDirectoryIfMissing, getXdgDirectory)
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory, (</>))
import System.IO (hPutStr)
import Tendril qualified
import Tendril.Editor (Indent (..), Plugins (..), Validity (..), defaultPlugins)
import Tendril.Effect (LineEditor, PromptSpec (..), ReadResult (..), commit, readInput, runCompleterFromHistory, runHistoryFile, runHistoryPure)
import Tendril.Render.Doc (Doc, doc, styled)
import Tendril.Render.Style (Color (..), Style (..), plain)
import Tendril.Run (Settings (..), defaultSettings, runLineEditor)
import Tendril.Text.Buffer (Buffer)
import Tendril.Widget.Prompt (textPrompt)

-- | What the command line asks for.
data Options = Options
  { -- | the history file; 'Nothing' for a history in memory only
    historyPath :: Maybe FilePath,
    -- | seconds between the timer's lines; 'Nothing' for no timer
    tick :: Maybe Int
  }

-- | Read inputs on the terminal until the user ends them.
main :: IO ()
main = do
  defaultHistory <- getXdgDirectory XdgState ("tendril" </> "history")
  getArgs >>= parse Options {historyPath = Just defaultHistory, tick = Nothing} >>= \case
    Left (code, message) -> do
      hPutStr (if code == ExitSuccess then stdout else stderr) (toString message)
      exitWith code
    Right opts -> do
      -- The history file's directory is made here: the history keeps an
      -- entry it cannot save in memory only, and never makes directories.
      traverse_ (createDirectoryIfMissing True . takeDirectory) opts.historyPath
      runEff . withHistory opts.historyPath . runCompleterFromHistory $
        runLineEditor defaultSettings {plugins = defaultPlugins {validate = const brackets}} $
          withTicker opts.tick session
  where
    withHistory = \case
      Just path -> runHistoryFile path
      Nothing -> fmap fst . runHistoryPure []

-- | Read inputs until the user ends them, printing each back.
session :: (LineEditor :> es) => Eff es ()
session =
  readInput PromptSpec {prompt = textPrompt plain {bold = True, foreground = Palette 2} "tendril> "} >>= \case
    Submitted t -> commit (echo t) >> session
    Interrupted -> session
    Eof -> pass

-- | An input printed back, below where it was read.
echo :: Text -> Doc
echo t = doc [styled plain {faint = True} ("=> " <> l) | l <- T.splitOn "\n" t]

-- | Run the body with a thread that commits a numbered line every so many
-- seconds, from outside the editor's thread.
withTicker :: (IOE :> es, LineEditor :> es) => Maybe Int -> Eff es a -> Eff es a
withTicker Nothing body = body
withTicker (Just secs) body = withEffToIO (ConcUnlift Persistent Unlimited) $ \unlift -> do
  let ticker n = do
        threadDelay (secs * 1_000_000)
        unlift (commit (doc [styled plain {foreground = Palette 4} ("tick " <> show @Text n)]))
        ticker (n + 1 :: Int)
  unlift $ bracket (liftIO (forkIO (ticker 1))) (liftIO . killThread) (const body)

-- | Whether an input is whole: it is not while a bracket it opens is not
-- closed, or its last line ends in a backslash, and the next line is
-- indented by two columns for each bracket open. A closing bracket with no
-- opening one is left to whatever reads the input.
brackets :: Buffer -> Validity
brackets b
  | open > 0 = Incomplete (Indent (T.replicate (2 * open) " "))
  | "\\" `T.isSuffixOf` t = Incomplete (Indent "")
  | otherwise = Complete
  where
    t = toText b
    open = max 0 (foldl' (\n c -> n + depth c) 0 (toString t))
    depth c
      | c `elem` ("([{" :: String) = 1
      | c `elem` (")]}" :: String) = -1
      | otherwise = 0 :: Int

-- | Read the command line.
parse :: Options -> [String] -> IO (Either (ExitCode, Text) Options)
parse opts = \case
  [] -> pure (Right opts)
  "--history" : path : rest -> parse opts {historyPath = Just path} rest
  "--no-history" : rest -> parse opts {historyPath = Nothing} rest
  "--tick" : n : rest | Just s <- readMaybe n, s > 0 -> parse opts {tick = Just s} rest
  ["--version"] -> pure (Left (ExitSuccess, "tendril-demo " <> Tendril.version <> "\n"))
  ["--help"] -> pure (Left (ExitSuccess, usage))
  _ -> pure (Left (ExitFailure 2, usage))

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
