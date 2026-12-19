-- | @canopy-fake-repl@ (DESIGN.md §11.4): an echo REPL that frames itself
-- with OSC 133, so the real PTY path is tested with no language installed.
--
-- Each prompt is @A@, @fake> @, @B@. An input is read as a line from the
-- terminal, or with @--channel@ as one frame from fd 3 (its length in
-- bytes, a newline, the bytes; §7.5). Then @C@, the output, and @D;0@:
--
-- * @flood N@ writes N numbered lines;
-- * @exit N@ exits with status N, at once;
-- * anything else is written back, each line as @=> line@.
--
-- The end of its input (EOF on the terminal, or a closed channel) exits 0.
module Main (main) where

import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8
import System.Exit (ExitCode (..))
import System.IO (hSetBinaryMode)
import System.Posix.IO (fdToHandle)

main :: IO ()
main = do
  args <- getArgs
  hSetBinaryMode stdout True
  hSetBuffering stdout (BlockBuffering Nothing)
  readInput <- case args of
    ["--channel"] -> do
      h <- fdToHandle 3
      hSetBinaryMode h True
      pure (frame h)
    [] -> hSetBinaryMode stdin True >> pure (line stdin)
    _ -> die "usage: canopy-fake-repl [--channel]"
  let loop = do
        out (mark "A" <> "fake> " <> mark "B")
        readInput >>= \case
          Nothing -> pass
          Just input -> do
            out (mark "C")
            run input
            out (mark "D;0")
            loop
  loop

-- | Write the bytes now.
out :: ByteString -> IO ()
out bs = BS.hPut stdout bs >> hFlush stdout

-- | An OSC 133 mark.
mark :: ByteString -> ByteString
mark m = "\ESC]133;" <> m <> "\a"

-- | Run one input.
run :: ByteString -> IO ()
run input = case BS8.words input of
  ["flood", n] | Just k <- readInt n -> out (BS.concat ["line " <> show i <> "\n" | i <- [1 .. k]])
  ["exit", n] | Just k <- readInt n -> exitWith (if k == 0 then ExitSuccess else ExitFailure k)
  _ -> out (BS.concat ["=> " <> l <> "\n" | l <- BS8.lines input])

-- | The whole of the bytes as a decimal number.
readInt :: ByteString -> Maybe Int
readInt bs = case BS8.readInt bs of
  Just (k, rest) | BS.null rest -> Just k
  _ -> Nothing

-- | A line from the terminal, without its line feed (or carriage return).
line :: Handle -> IO (Maybe ByteString)
line h =
  hIsEOF h >>= \case
    True -> pure Nothing
    False -> Just . BS8.filter (/= '\r') <$> BS8.hGetLine h

-- | One frame from the side channel.
frame :: Handle -> IO (Maybe ByteString)
frame h =
  hIsEOF h >>= \case
    True -> pure Nothing
    False -> do
      len <- BS8.hGetLine h
      case readInt len of
        Just n | n >= 0 -> do
          bs <- BS.hGet h n
          pure (if BS.length bs == n then Just bs else Nothing)
        _ -> pure Nothing
