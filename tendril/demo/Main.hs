-- | @tendril-demo@: tendril as a standalone readline (DESIGN.md §5.1). It
-- reads inputs with the Emacs keymap, keeps their history in a file,
-- completes words and hints whole inputs from that history, and prints each
-- input it reads back above the next one. With @--tick@ a timer prints a
-- line above the input while it is being edited, to show output arriving
-- while the user types (§5.8's 'Tendril.Effect.commit').
--
-- An input whose brackets are not closed (outside its strings and character
-- literals), or whose last line ends in a backslash, goes on to a new line
-- on Enter; M-Enter, S-Enter and C-j always do. C-c throws the input away
-- and C-d on an empty input ends the program.
module Main (main) where

import Control.Concurrent (forkIO, killThread, threadDelay)
import Control.Exception (IOException, try)
import Data.Text qualified as T
import Effectful (Eff, IOE, Limit (..), Persistence (..), UnliftStrategy (..), runEff, withEffToIO, (:>))
import Effectful.Exception (bracket)
import System.Directory (XdgDirectory (..), getXdgDirectory)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (hPutStr)
import Tendril.Demo (Options (..), brackets, parse, prepareHistory)
import Tendril.Editor (Plugins (..), defaultPlugins)
import Tendril.Effect (LineEditor, PromptSpec (..), ReadResult (..), commit, readInput, runCompleterFromHistory, runHistoryFile, runHistoryPure)
import Tendril.Render.Doc (Doc, doc, styled)
import Tendril.Render.Style (Color (..), Style (..), plain)
import Tendril.Run (Settings (..), defaultSettings, runLineEditor)
import Tendril.Widget.Prompt (textPrompt)

-- | Read inputs on the terminal until the user ends them.
main :: IO ()
main = do
  -- A home that cannot be found leaves the history in memory only.
  defaultHistory <- rightToMaybe <$> try @IOException (getXdgDirectory XdgState ("tendril" </> "history"))
  args <- getArgs
  case parse Options {historyPath = defaultHistory, tick = Nothing} args of
    Left (code, message) -> do
      hPutStr (if code == ExitSuccess then stdout else stderr) (toString message)
      exitWith code
    Right opts -> do
      traverse_ prepareHistory opts.historyPath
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
  readInput PromptSpec {prompt = textPrompt plain {bold = True, foreground = Palette 2} "tendril> ", afterSubmit = Just . echo} >>= \case
    Submitted _ -> session
    Interrupted -> session
    Eof -> pass

-- | An input printed back, below where it was read: in the same write as
-- the input, so the timer's lines never come between them (D46).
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
