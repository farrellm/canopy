-- | "Tendril.Effect"'s interpreters (DESIGN.md §5.5): the history in memory
-- and in a file, and the completer that answers from the history.
module Test.Tendril.Effect (tests) where

import Data.Text qualified as T
import Effectful (runEff, runPureEff)
import System.Directory (doesFileExist, getTemporaryDirectory, removeDirectoryRecursive, removeFile)
import System.IO (hClose, openTempFile)
import System.Posix.Files (accessModes, fileMode, getFileStatus, intersectFileModes, nullFileMode, ownerModes, ownerReadMode, ownerWriteMode, setFileMode, unionFileModes)
import Tendril.Editor (Candidate (..), CompletionList (..), EditorState, HistoryEntry (..), HistoryQuery (..), Revision, editor)
import Tendril.Effect
import Tendril.Keymap.Emacs (emacs)
import Tendril.Text.Buffer (fromText)
import Tendril.Text.Units (offset, range)
import Tendril.Widget.Hint (Hint (..))
import Test.QuickCheck (Gen, arbitrary, elements, forAll, listOf, listOf1, (===))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Test.Tasty.QuickCheck (testProperty)

tests :: TestTree
tests =
  testGroup
    "Tendril.Effect"
    [ testProperty "a history file's entries read back as they were kept" $
        forAll (listOf genEntry) $ \es ->
          decodeEntries (foldMap encodeEntry es) === es,
      testCase "the history in memory: newest first, the newest not kept twice" $ do
        let ((found, again), kept) = runPureEff . runHistoryPure [HistoryEntry "old"] $ do
              remember (HistoryEntry "a")
              remember (HistoryEntry "b")
              remember (HistoryEntry "b")
              (,) <$> recall (query "" 0 10) <*> recall (query "" 1 1)
        found @?= map HistoryEntry ["b", "a", "old"]
        again @?= [HistoryEntry "a"]
        kept @?= found,
      testCase "the history in a file: appended to, and read back by the next" $ do
        dir <- getTemporaryDirectory
        (path, h) <- openTempFile dir "tendril-history"
        hClose h
        removeFile path
        runEff . runHistoryFile path $ do
          remember (HistoryEntry "one")
          remember (HistoryEntry "two\nlines")
          remember (HistoryEntry "two\nlines")
        found <- runEff . runHistoryFile path $ do
          remember (HistoryEntry "three")
          recall (query "" 0 10)
        bytes <- readFileBS path
        removeFile path
        found @?= map HistoryEntry ["three", "two\nlines", "one"]
        bytes @?= "one\ntwo\\nlines\nthree\n",
      -- Regression 77 (DESIGN.md §5.5): runHistoryFile read the file
      -- unguarded, so one that existed but could not be read ended the
      -- program before its first input.
      testCase "regression 77: a history file that cannot be read is an empty history" $ do
        dir <- getTemporaryDirectory
        (path, h) <- openTempFile dir "tendril-history"
        hClose h
        writeFileBS path "old\n"
        setFileMode path nullFileMode
        found <- runEff . runHistoryFile path $ do
          remember (HistoryEntry "new")
          recall (query "" 0 10)
        removeFile path
        found @?= [HistoryEntry "new"],
      -- Regression 78 (DESIGN.md §5.5): a history file was made with the
      -- umask's mode, 0644 under the usual one, so others could read what
      -- was typed.
      testCase "regression 78: a history file is made readable by its owner only" $ do
        dir <- getTemporaryDirectory
        (path, h) <- openTempFile dir "tendril-history"
        hClose h
        removeFile path
        runEff . runHistoryFile path $ remember (HistoryEntry "secret")
        mode <- fileMode <$> getFileStatus path
        removeFile path
        intersectFileModes mode accessModes @?= unionFileModes ownerReadMode ownerWriteMode,
      -- Regression 88 (§5.5): runHistoryFile made a history file's missing
      -- directories with the umask's mode, though they are its owner's
      -- alone, as the file is.
      testCase "regression 88: a history file's missing directories are made with it, its owner's alone" $ do
        dir <- getTemporaryDirectory
        (missing, h) <- openTempFile dir "tendril-history-dir"
        hClose h
        removeFile missing
        runEff . runHistoryFile (missing <> "/state/history") $ remember (HistoryEntry "one")
        made <- doesFileExist (missing <> "/state/history")
        modes <- traverse (fmap ((`intersectFileModes` accessModes) . fileMode) . getFileStatus) [missing, missing <> "/state"]
        removeDirectoryRecursive missing
        made @?= True
        modes @?= replicate 2 ownerModes,
      -- Regression 83 (§5.1, §5.5): tendril-demo made the history file's
      -- directory itself, before the first prompt, and one that could not be
      -- made threw, though a history that cannot be saved is kept in memory
      -- and ends nothing. runHistoryFile now makes it, under its guard.
      testCase "regression 83: a history file whose directory cannot be made keeps its entries in memory" $ do
        dir <- getTemporaryDirectory
        (file, h) <- openTempFile dir "tendril-history-file"
        hClose h
        -- A directory under a plain file cannot be made.
        found <- runEff . runHistoryFile (file <> "/state/history") $ do
          remember (HistoryEntry "one")
          recall (query "" 0 10)
        removeFile file
        found @?= [HistoryEntry "one"],
      testCase "a word written with a combining mark is one word" $ do
        let history = [HistoryEntry "cafe\x301s x"]
            (list, _) = runPureEff . runHistoryPure history . runCompleterFromHistory $ completions rev (fromText "cafe\x301") (offset 5)
        historyWords history @?= ["cafe\x301s", "x"]
        list.replacing @?= range (offset 0) (offset 5)
        map (.insert) list.candidates @?= ["cafe\x301s"],
      testCase "a query matches inside an entry, skips and limits" $ do
        let (found, _) = runPureEff . runHistoryPure (map HistoryEntry ["xab", "b", "ab", "cab"]) $ recall (query "ab" 1 1)
        found @?= [HistoryEntry "ab"],
      testCase "a word is completed from the history's words, newest first" $ do
        let history = map HistoryEntry ["max 1", "map f xs", "ma"]
            (list, _) = runPureEff . runHistoryPure history . runCompleterFromHistory $ completions rev (fromText "x ma") (offset 4)
        list.replacing @?= range (offset 2) (offset 4)
        map (.insert) list.candidates @?= ["max", "map"],
      testCase "no word at the cursor, no completions" $ do
        let (list, _) = runPureEff . runHistoryPure [HistoryEntry "map"] . runCompleterFromHistory $ completions rev (fromText "x ") (offset 2)
        list.candidates @?= [],
      testCase "a hint is the rest of the newest entry that starts with the text" $ do
        let history = map HistoryEntry ["print(2)", "x = print", "print(1)"]
            (hints, _) = runPureEff . runHistoryPure history . runCompleterFromHistory $ do
              (,,) <$> suggestion rev (fromText "pri") <*> suggestion rev (fromText "print(2)") <*> suggestion rev (fromText "y")
        hints @?= (Just (Hint "nt(2)"), Nothing, Nothing),
      testCase "a hint is found past the first page of entries" $ do
        let history = map HistoryEntry (replicate 100 "ab" <> ["abc"])
            (h, _) = runPureEff . runHistoryPure history . runCompleterFromHistory $ suggestion rev (fromText "ab")
        h @?= Just (Hint "c")
    ]
  where
    query m s l = HistoryQuery {from = rev, matching = m, skip = s, limit = l}

-- | A revision for the queries, which the history does not read.
rev :: Revision
rev = (editor emacs :: EditorState ()).revision

-- | An entry the editor would record: not empty, any text.
genEntry :: Gen Text
genEntry = liftA2 (<>) (T.pack <$> listOf1 (elements "ab\\n\n\t é😀")) (T.pack <$> listOf arbitrary)
