{-# LANGUAGE StrictData #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeFamilies #-}

-- | tendril's effects (DESIGN.md §5.5, §5.8, §2.7): the line editor itself,
-- and the two slow plug-ins a standalone editor answers its requests with.
--
-- * 'LineEditor' reads an input, and prints output above the one being
--   edited. "Tendril.Run"'s @runLineEditor@ interprets it on the host
--   terminal, over 'Tendril.Editor.step'.
-- * 'Completer' answers 'WantCompletion' and 'WantHint'. Its trivial
--   interpreter completes a word from the words in the history, and hints
--   the rest of the newest entry that starts with the text, as fish does.
-- * 'History' answers 'WantHistory' and keeps what 'Record' asks. Its real
--   interpreter is an append-only file, its trivial one a list in memory.
--
-- Each is dynamically dispatched, so an application or a test gives its own
-- interpreter (canopy answers completion from its language server, M5).
-- The completer is called on a thread of its own, so its interpreter must
-- be safe to run from one; the history is called on the editor's, and on
-- the completer's too when the completer asks it, as
-- 'runCompleterFromHistory' does, so a history's state is shared state.
module Tendril.Effect
  ( -- * The line editor
    LineEditor (..),
    PromptSpec (..),
    promptSpec,
    ReadResult (..),
    readInput,
    commit,
    redraw,

    -- * Completion and hints
    Completer (..),
    completions,
    suggestion,
    runCompleterFromHistory,
    runNoCompleter,
    historyWords,

    -- * History
    History (..),
    recall,
    remember,
    runHistoryFile,
    runHistoryPure,
    recallFrom,
    encodeEntry,
    decodeEntries,
  )
where

import Control.Exception (IOException, bracket, throwIO, try)
import Data.ByteString qualified as BS
import Data.Char (isAlphaNum, isMark)
import Data.Sequence qualified as Seq
import Data.Text qualified as T
import Effectful (Eff, Effect, IOE, (:>))
import Effectful.Dispatch.Dynamic (interpret, reinterpret)
import Effectful.State.Static.Shared qualified as Shared
import Effectful.TH (makeEffect)
import System.Directory (doesDirectoryExist, doesFileExist)
import System.FilePath (takeDirectory)
import System.IO.Error (isAlreadyExistsError)
import System.Posix.Directory (createDirectory)
import System.Posix.Files (ownerModes, ownerReadMode, ownerWriteMode, unionFileModes)
import System.Posix.IO (OpenFileFlags (..), OpenMode (..), closeFd, defaultFileFlags, openFd)
import System.Posix.IO.ByteString (fdWrite)
import Tendril.Editor (Candidate (..), CompletionList (..), HistoryEntry (..), HistoryQuery (..), Revision)
import Tendril.Render.Doc (Doc)
import Tendril.Text.Buffer (Buffer, clustersBefore)
import Tendril.Text.Units (Offset, Unit (..), range)
import Tendril.Widget.Hint (Hint (..))
import Tendril.Widget.Prompt (Prompt)

-- * The line editor

-- | What to read an input with.
data PromptSpec = PromptSpec
  { -- | the prompt drawn before it
    prompt :: Prompt,
    -- | what to print below an input submitted with this text, in the same
    -- write as the input, so that no commit from another thread comes
    -- between them (D46); 'Nothing' for nothing. It is evaluated whole
    -- before the read ends: if that throws, the read ends with the
    -- exception, as an interrupted one does, and the input and the key that
    -- submitted it are kept, so the next read submits it again
    afterSubmit :: Text -> Maybe Doc
  }

-- | Read with this prompt, printing nothing after the input.
promptSpec :: Prompt -> PromptSpec
promptSpec p = PromptSpec {prompt = p, afterSubmit = const Nothing}

-- | How reading an input ended.
data ReadResult
  = -- | The input was submitted: its text.
    Submitted Text
  | -- | The user ended input (C-d on an empty input), or the terminal is
    -- gone.
    Eof
  | -- | The user interrupted (C-c): the input is thrown away.
    Interrupted
  deriving stock (Eq, Show)

-- | The line editor.
data LineEditor :: Effect where
  -- | Read one input, which may be many lines, with this prompt. A read
  -- an exception ends (a 'System.Timeout.timeout') erases what it drew,
  -- and the next read goes on with the input as it was and the keys it had
  -- not read.
  ReadInput :: PromptSpec -> LineEditor m ReadResult
  -- | Print a document above the input being edited, into the host's
  -- scrollback, or where the cursor is when none is: output that arrives
  -- while the user types. Safe to call from any thread.
  Commit :: Doc -> LineEditor m ()
  -- | Draw the input again, whole.
  Redraw :: LineEditor m ()

makeEffect ''LineEditor

-- * History, declared before the completer whose interpreter asks it

-- | The history of inputs.
data History :: Effect where
  -- | The entries a query asks for, newest first ('WantHistory').
  Recall :: HistoryQuery -> History m [HistoryEntry]
  -- | Keep an entry, as the newest ('Record').
  Remember :: HistoryEntry -> History m ()

makeEffect ''History

-- * Completion and hints

-- | The slow plug-ins about the text: completions and hints. Each is asked
-- for a revision of the text (the requests' 'Revision'), which an
-- interpreter may pass on, as the history's queries need.
data Completer :: Effect where
  -- | The completions for the text at the cursor ('WantCompletion').
  Completions :: Revision -> Buffer -> Offset 'CodePoint -> Completer m CompletionList
  -- | A hint for the text, what may follow its end ('WantHint').
  Suggestion :: Revision -> Buffer -> Completer m (Maybe Hint)

makeEffect ''Completer

-- | Complete from the history and hint from it: a word is completed by the
-- words of the entries that contain it, newest first, and a text is hinted
-- the rest of the newest entry that starts with it and is longer. A word is
-- a run of letters, digits, combining marks and underscores; the word
-- completed is the one
-- the cursor ends, and with none there is no completion.
runCompleterFromHistory :: (History :> es) => Eff (Completer : es) a -> Eff es a
runCompleterFromHistory = interpret $ \_ -> \case
  Completions rev b at -> do
    let taken = takeWhile (isWord . snd) (clustersBefore b at)
        word = T.concat (reverse (map snd taken))
        start = range (maybe at fst (viaNonEmpty last taken)) at
    if T.null word
      then pure (CompletionList (range at at) [])
      else do
        es <- recall HistoryQuery {from = rev, matching = word, skip = 0, limit = completionEntries}
        let ws = filter (\w -> word `T.isPrefixOf` w && w /= word) (historyWords es)
        pure CompletionList {replacing = start, candidates = [Candidate {insert = w, detail = Nothing} | w <- ws]}
  Suggestion rev b -> do
    let t = toText b
    if T.null t
      then pure Nothing
      else do
        es <- recall HistoryQuery {from = rev, matching = t, skip = 0, limit = hintEntries}
        pure (listToMaybe [Hint (T.drop (T.length t) e) | HistoryEntry e <- es, t `T.isPrefixOf` e, e /= t])
  where
    isWord c = T.all isWordChar c && not (T.null c)

-- | No completions and no hints.
runNoCompleter :: Eff (Completer : es) a -> Eff es a
runNoCompleter = interpret $ \_ -> \case
  Completions _ _ at -> pure (CompletionList (range at at) [])
  Suggestion _ _ -> pure Nothing

-- | How many entries the history completer reads for a word's completions.
completionEntries :: Word
completionEntries = 1024

-- | How many entries the history completer reads looking for a hint.
hintEntries :: Word
hintEntries = 4096

-- | The distinct words of the entries, in order: a word is a run of
-- letters, digits, combining marks and underscores.
--
-- >>> historyWords [HistoryEntry "map f xs", HistoryEntry "f x_1 = map"]
-- ["map","f","xs","x_1"]
historyWords :: [HistoryEntry] -> [Text]
historyWords = ordNub . concatMap (\(HistoryEntry e) -> filter (not . T.null) (T.split (not . isWordChar) e))

-- | Whether a character is part of a word, for completion: a combining mark
-- is, so that a letter written with one (@e@ and U+0301) stays in its word.
isWordChar :: Char -> Bool
isWordChar c = isAlphaNum c || isMark c || c == '_'

-- * History

-- | The entries of a history, newest first, that a query asks for: those
-- that contain its text, after the ones it skips, at most its limit.
--
-- >>> import Tendril.Editor (EditorState, editor)
-- >>> import Tendril.Keymap.Emacs (emacs)
-- >>> let q = HistoryQuery {from = (editor emacs :: EditorState ()).revision, matching = "a", skip = 1, limit = 2}
-- >>> recallFrom (Seq.fromList ["ab", "b", "ca", "a", "da"]) q
-- [HistoryEntry "ca",HistoryEntry "a"]
recallFrom :: Seq Text -> HistoryQuery -> [HistoryEntry]
recallFrom es q =
  map HistoryEntry
    . take (fromIntegral q.limit)
    . drop (fromIntegral q.skip)
    . filter (q.matching `T.isInfixOf`)
    $ toList es

-- | Keep an entry, newest first, unless it is the newest already.
keep :: Text -> Seq Text -> Seq Text
keep e es = case Seq.lookup 0 es of
  Just newest | newest == e -> es
  _ -> e Seq.<| es

-- | A history in memory, starting with these entries, newest first: what it
-- ends with is returned beside the result.
runHistoryPure :: [HistoryEntry] -> Eff (History : es) a -> Eff es (a, [HistoryEntry])
runHistoryPure initial =
  reinterpret (fmap (second (map HistoryEntry . toList)) . Shared.runState (Seq.fromList [e | HistoryEntry e <- initial])) $ \_ -> \case
    Recall q -> (`recallFrom` q) <$> Shared.get
    Remember (HistoryEntry e) -> Shared.modify (keep e)

-- | A history kept in a file, one entry to a line ('encodeEntry'), oldest
-- first: read once at the start, and each entry remembered appended to it
-- at once, so the file is only ever appended to and two editors can share
-- one. An entry equal to the newest is not kept again. A file that does not
-- exist, or cannot be read, is an empty history; one that does not exist is
-- made when the first entry is kept, readable by its owner only, as a
-- shell's history is, and so are the directories it is in. An entry the
-- file cannot take (its directory cannot be made, or is not writable) is
-- kept in memory only: a history that cannot be read or saved never ends an
-- input.
runHistoryFile :: (IOE :> es) => FilePath -> Eff (History : es) a -> Eff es a
runHistoryFile path action = do
  exists <- liftIO (doesFileExist path)
  initial <-
    if exists
      then liftIO (either (const []) decodeEntries <$> try @IOException (readFileBS path))
      else pure []
  entries <- liftIO (newIORef (Seq.fromList (reverse initial)))
  (`interpret` action) $ \_ -> \case
    Recall q -> liftIO ((`recallFrom` q) <$> readIORef entries)
    Remember (HistoryEntry e) -> liftIO $ do
      kept <- atomicModifyIORef' entries (\es -> let es' = keep e es in (es', Seq.length es' /= Seq.length es))
      when kept . void . try @IOException $ do
        makeOwnDirectories (takeDirectory path)
        appendTo path (encodeEntry e)

-- | Make a directory and any it is in that do not exist, each readable,
-- writable and searchable by its owner only.
makeOwnDirectories :: FilePath -> IO ()
makeOwnDirectories dir = do
  exists <- doesDirectoryExist dir
  unless exists $ do
    let parent = takeDirectory dir
    when (parent /= dir) (makeOwnDirectories parent)
    made <- try @IOException (createDirectory dir ownerModes)
    whenLeft_ made $ \err -> unless (isAlreadyExistsError err) (throwIO err)

-- | Append bytes to a file, made readable and writable by its owner only if
-- it does not exist.
appendTo :: FilePath -> ByteString -> IO ()
appendTo path bs = bracket open closeFd (`writeAll` bs)
  where
    open = openFd path WriteOnly defaultFileFlags {append = True, creat = Just (unionFileModes ownerReadMode ownerWriteMode)}
    writeAll fd b = unless (BS.null b) $ do
      n <- fdWrite fd b
      writeAll fd (BS.drop (fromIntegral n) b)

-- | An entry as a line of the history file, in UTF-8: a backslash is
-- doubled and a line feed written @\\n@, so that an input of many lines is
-- one line.
--
-- >>> encodeEntry "a\\b\nc"
-- "a\\\\b\\nc\n"
encodeEntry :: Text -> ByteString
encodeEntry e = encodeUtf8 (T.concatMap escape e <> "\n")
  where
    escape = \case
      '\\' -> "\\\\"
      '\n' -> "\\n"
      c -> T.singleton c

-- | The entries of a history file, oldest first. A backslash before anything
-- but @n@ or a backslash is kept as it is, and bytes that are not UTF-8 are
-- replaced, so any file reads.
--
-- >>> decodeEntries (encodeEntry "a\\b\nc" <> encodeEntry "d")
-- ["a\\b\nc","d"]
decodeEntries :: ByteString -> [Text]
decodeEntries = map (unescape . decodeUtf8) . filter (not . BS.null) . BS.split 10
  where
    unescape t = case T.breakOn "\\" t of
      (before, rest) -> case T.uncons (T.drop 1 rest) of
        Nothing -> before <> rest
        Just ('n', more) -> before <> "\n" <> unescape more
        Just ('\\', more) -> before <> "\\" <> unescape more
        Just (c, more) -> before <> "\\" <> T.singleton c <> unescape more
