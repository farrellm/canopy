{-# LANGUAGE CApiFFI #-}

-- | The host terminal as a device (DESIGN.md §5.7, §5.8): raw mode, its size
-- and its changes, reading and writing its bytes, and probing what it can
-- do. The one module that touches the terminal; everything it reads is
-- decoded by "Tendril.Term.Input" and everything it writes made by
-- "Tendril.Term.Output" and "Tendril.Term.Caps".
--
-- __Raw mode never outlives the program.__ 'withRaw' enters it under
-- 'bracket', and puts the terminal back as it found it however the body
-- ends. A stop (@SIGTSTP@, which 'suspend' sends) first sends the 'Modes'
-- off and puts the terminal back, so the shell gets a cooked terminal; the
-- return (@SIGCONT@) enters raw mode again, turns the modes back on and
-- runs the caller's action, which redraws. A fatal signal (@SIGHUP@,
-- @SIGTERM@, @SIGQUIT@) puts the terminal back and then ends the program
-- as the signal would have. @SIGINT@ is left to GHC's runtime, which
-- throws 'UserInterrupt' to the main thread, so 'bracket' puts the
-- terminal back; in raw mode Ctrl-C is a key, not a signal. Putting the
-- terminal back also shows the cursor, which a frame may have hidden.
--
-- __A frame goes through 'write'__, which holds the lock the handlers take,
-- so a signal's bytes never land inside a frame's, and nothing is drawn
-- while the program is stopped.
module Tendril.Term.Tty
  ( -- * The terminal
    Tty (..),
    stdTty,

    -- * Raw mode
    Raw,
    withRaw,
    useModes,
    write,
    suspend,

    -- * Size
    size,
    onResize,

    -- * Bytes
    Received (..),
    receive,
    listen,
    now,
    hungUp,

    -- * Probing
    probe,
  )
where

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.MVar (modifyMVar, modifyMVar_, withMVar)
import Control.Exception (bracket, finally, onException, throwIO, try)
import Data.Bits (shiftR, (.&.))
import Data.ByteString qualified as BS
import Foreign.C.Error (Errno (..), eIO, ePIPE)
import Foreign.C.Types (CInt (..))
import GHC.Clock (getMonotonicTimeNSec)
import GHC.Conc (threadWaitRead)
import GHC.IO.Exception (IOException (..))
import System.Posix.IO.ByteString (fdRead, fdWrite, stdInput, stdOutput)
import System.Posix.Process (getProcessGroupID)
import System.Posix.Signals
  ( Handler (..),
    Signal,
    installHandler,
    raiseSignal,
    sigCONT,
    sigHUP,
    sigQUIT,
    sigTERM,
    sigTSTP,
    signalProcessGroup,
  )
import System.Posix.Signals.Exts (sigWINCH)
import System.Posix.Terminal
  ( TerminalAttributes,
    TerminalMode (..),
    TerminalState (..),
    getTerminalAttributes,
    setTerminalAttributes,
    withMinInput,
    withTime,
    withoutMode,
  )
import System.Posix.Types (Fd (..))
import System.Timeout (timeout)
import Tendril.Edit.Undo (Time, millis)
import Tendril.Term.Caps (Caps, Modes (..), complete, heard, queries, unknown)
import Tendril.Term.Input (Decoder, InputEvent (..), Size (..), decode, expire, waiting)

-- | The terminal's two ends: where its input is read, and where output is
-- written. Usually one device, open twice.
data Tty = Tty
  { -- | read from, and put in raw mode
    input :: Fd,
    -- | written to, and asked its size
    output :: Fd
  }
  deriving stock (Eq, Show)

-- | Standard input and output.
stdTty :: Tty
stdTty = Tty {input = stdInput, output = stdOutput}

-- * Raw mode

-- | Raw mode, entered by 'withRaw'.
data Raw = Raw
  { tty :: Tty,
    cooked :: TerminalAttributes,
    rawAttributes :: TerminalAttributes,
    resumed :: IO (),
    -- Taken by whatever changes the terminal's state, so a signal's
    -- handler and the body never interleave their writes.
    state :: MVar RawState
  }

-- | Where raw mode is.
data RawState = RawState
  { -- | the modes turned on, sent off on a stop or on leaving
    modes :: Modes,
    -- | 'Entered' while the body runs, 'Stopped' between a stop and the
    -- return, 'Done' once 'withRaw' has put the terminal back
    phase :: Phase,
    -- | how many times the program has returned from a stop
    returns :: Word
  }

-- | Where raw mode is.
data Phase = Entered | Stopped | Done
  deriving stock (Eq, Show)

-- | Run the body with the terminal in raw mode, and put it back as it was
-- however the body ends: no echo, no line editing, no signals from keys
-- (Ctrl-C, Ctrl-Z and Ctrl-\\ are bytes), no flow control (Ctrl-S and Ctrl-Q
-- are bytes), CR not made LF, and a read that returns once one byte has
-- come. Output processing is kept, as prompt_toolkit keeps it. The action
-- is run after each return from a stop, raw mode entered again: it should
-- redraw, since the shell has drawn over the live region. It runs on a
-- signal handler's thread.
withRaw :: Tty -> IO () -> (Raw -> IO a) -> IO a
withRaw t onResume body = do
  cooked <- getTerminalAttributes t.input
  st <- newMVar RawState {modes = mempty, phase = Entered, returns = 0}
  let r = Raw {tty = t, cooked, rawAttributes = makeRaw cooked, resumed = onResume, state = st}
  bracket (enter r) (leave r) (const (body r))
  where
    -- The handlers first, so no signal finds the terminal raw with none to
    -- put it back; then raw mode, under the lock, unless a handler has
    -- already put the terminal back (a fatal signal) or is stopping.
    enter r = do
      olds <- traverse install (handlers r)
      let raw = modifyMVar_ r.state $ \s -> s <$ when (s.phase == Entered) (rawAgain r)
      raw `onException` uninstall olds
      pure olds
    -- A stop or fatal signal ignored before (@nohup@'s @SIGHUP@, a launcher
    -- without job control's @SIGTSTP@) stays ignored: it would neither stop
    -- nor kill. @SIGCONT@'s continuing cannot be ignored, so it is caught.
    install (s, h) = do
      old <- installHandler s h Nothing
      case old of
        Ignore | s /= sigCONT -> void (installHandler s Ignore Nothing)
        _ -> pass
      pure (s, old)
    uninstall = traverse_ (\(s, h) -> installHandler s h Nothing)
    leave r olds = do
      finish r
      uninstall olds

-- | The handlers 'withRaw' installs.
handlers :: Raw -> [(Signal, Handler)]
handlers r =
  [ (sigTSTP, Catch (stop r)),
    (sigCONT, Catch (continue r)),
    (sigHUP, Catch (fatal r sigHUP)),
    (sigTERM, Catch (fatal r sigTERM)),
    (sigQUIT, Catch (fatal r sigQUIT))
  ]

-- | Raw attributes from cooked ones.
makeRaw :: TerminalAttributes -> TerminalAttributes
makeRaw a =
  foldl'
    withoutMode
    a
    [ EnableEcho,
      ProcessInput,
      KeyboardInterrupts,
      ExtendedFunctions,
      StartStopOutput,
      StartStopInput,
      MapCRtoLF,
      MapLFtoCR,
      IgnoreCR
    ]
    `withMinInput` 1
    `withTime` 0

-- | Turn modes on, in place of any turned on before (which are sent off
-- first), and send them off when raw mode is left or stopped.
useModes :: Raw -> Modes -> IO ()
useModes r m = modifyMVar_ r.state $ \s -> do
  when (s.phase == Entered) (send r.tty (s.modes.off <> m.on))
  pure s {modes = m}

-- | Write bytes, such as a frame, while raw mode is entered: under the lock
-- the signal handlers take, so their bytes never land inside these. Nothing
-- is written while the program is stopped or once raw mode is left, and
-- then 'False' is returned: what the frame assumed drawn is not, so the
-- driver draws whole next, as it does when 'withRaw''s action runs on the
-- return. Every byte tendril writes to the terminal goes through this or
-- through a handler, under the lock.
write :: Raw -> ByteString -> IO Bool
write r bs = withMVar r.state $ \s ->
  if s.phase == Entered then True <$ send r.tty bs else pure False

-- | Stop the program as Ctrl-Z would in a cooked terminal: send @SIGTSTP@
-- to its process group. The handler 'withRaw' installed puts the terminal
-- back before the stop, and enters raw mode again after it. Returns at
-- once.
suspend :: Raw -> IO ()
suspend _ = getProcessGroupID >>= signalProcessGroup sigTSTP

-- | @SIGTSTP@: put the terminal back and stop, as the default action would;
-- on the return, have the handler back for the next.
stop :: Raw -> IO ()
stop r = do
  -- The default action is installed under the lock too, and not once
  -- 'withRaw' has put the handler before back, which it would overwrite.
  before <- modifyMVar r.state $ \s -> do
    when (s.phase /= Done) (void (installHandler sigTSTP Default Nothing))
    s' <- if s.phase == Entered then s {phase = Stopped} <$ restore r s.modes else pure s
    pure (s', s.returns)
  raiseSignal sigTSTP
  -- Back from the stop, or from none. The handler is put back under the
  -- lock, so that 'withRaw' cannot have put the one before back first.
  withMVar r.state $ \s ->
    when (s.phase /= Done) (void (installHandler sigTSTP (Catch (stop r)) Nothing))
  -- A stop to an orphaned process group (a program its terminal started, with
  -- no shell's job control) is discarded, and no SIGCONT follows, so raw mode
  -- is entered again here if 'continue' has not. It is given the time to: if
  -- both did, the caller would redraw twice, the second over the first. A
  -- later stop, after a return, is not this one's to end.
  threadDelay continueWait
  back <- modifyMVar r.state $ \s ->
    if s.phase == Stopped && s.returns == before then reenter r s else pure (s, False)
  when back r.resumed

-- | How long a stop waits for the @SIGCONT@ that ended it to be handled, in
-- microseconds, before it is taken to have been discarded.
continueWait :: Int
continueWait = 50_000

-- | @SIGCONT@: enter raw mode again after a stop. After a stop the program
-- could not catch (@SIGSTOP@) the terminal is put in raw mode again too, in
-- case the shell put it back. Either way the caller redraws.
continue :: Raw -> IO ()
continue r = do
  live <- modifyMVar r.state $ \s -> case s.phase of
    Stopped -> reenter r s
    Entered -> (s, True) <$ rawAgain r
    Done -> pure (s, False)
  when live r.resumed

-- | Raw mode and the modes back on, after a stop: the state entered again,
-- and that the caller's action should run.
reenter :: Raw -> RawState -> IO (RawState, Bool)
reenter r s = do
  rawAgain r
  send r.tty s.modes.on
  pure (s {phase = Entered, returns = s.returns + 1}, True)

-- | Put the terminal in raw mode.
rawAgain :: Raw -> IO ()
rawAgain r = setTerminalAttributes r.tty.input r.rawAttributes Immediately

-- | Put the terminal back for good, unless it is already back.
finish :: Raw -> IO ()
finish r = modifyMVar_ r.state $ \s -> do
  when (s.phase == Entered) (restore r s.modes)
  pure s {phase = Done}

-- | A fatal signal: put the terminal back, then die of it. Putting it back
-- waits for the lock, which a write blocked on a host that reads nothing
-- holds, and its own write would block too; so after 'fatalWait' the
-- cooked attributes are set at once, with no lock and nothing written, and
-- the program dies anyway (D42).
fatal :: Raw -> Signal -> IO ()
fatal r sig = do
  done <- newEmptyMVar
  _ <- forkIO (finish r `finally` putMVar done ())
  back <- timeout fatalWait (takeMVar done)
  when (isNothing back) $
    void (try @IOException (setTerminalAttributes r.tty.input r.cooked Immediately))
  void (installHandler sig Default Nothing)
  raiseSignal sig

-- | How long a fatal signal waits to put the terminal back properly, in
-- microseconds.
fatalWait :: Int
fatalWait = 200_000

-- | Send the modes off, show the cursor (a frame may have hidden it), and
-- put the terminal's attributes back, once what was written has gone out.
-- The return's redraw sets the cursor's visibility again. Best effort: a terminal that hung up cannot be
-- put back, and that is no error.
restore :: Raw -> Modes -> IO ()
restore r m = do
  void (try @IOException (send r.tty (m.off <> "\ESC[?25h")))
  void (try @IOException (setTerminalAttributes r.tty.input r.cooked WhenDrained))

-- * Size

foreign import capi unsafe "tendril_tty.h tendril_tty_size"
  c_tendril_tty_size :: CInt -> IO Word64

-- | The terminal's size, as the kernel has it: columns and rows, and the
-- text area in pixels (0 where the terminal does not say). 'Nothing' when
-- the output is no terminal.
size :: Tty -> IO (Maybe Size)
size t = do
  let Fd fd = t.output
  w <- c_tendril_tty_size fd
  pure $
    if w == maxBound
      then Nothing
      else Just Size {rows = field 0 w, columns = field 16 w, width = field 32 w, height = field 48 w}
  where
    field n w = fromIntegral ((w `shiftR` n) .&. 0xFFFF)

-- | Run the body with the action run on each @SIGWINCH@, on a signal
-- handler's thread: the terminal's size changed, and 'size' gives the new
-- one. The handler before is put back after.
--
-- The action should only tell the thread that draws (put an event on its
-- queue), never draw itself: a frame drawn from two threads interleaves,
-- and dragging a window's edge sends a burst of signals, which the drawing
-- thread can take as one. That thread then sends
-- "Tendril.Term.Output"'s @resized@ for the new width and draws whole. A
-- host with in-band resize reports ("Tendril.Term.Caps"'s @inBandResize@)
-- also reports the size in its input, in order with the keys.
onResize :: IO () -> IO a -> IO a
onResize act body =
  bracket
    (installHandler sigWINCH (Catch act) Nothing)
    (\old -> installHandler sigWINCH old Nothing)
    (const body)

-- * Bytes

-- | Write all of the bytes, taking no lock: only under it, or for 'withRaw'
-- itself.
send :: Tty -> ByteString -> IO ()
send t bs
  | BS.null bs = pure ()
  | otherwise = do
      n <- fdWrite t.output bs
      send t (BS.drop (fromIntegral n) bs)

-- | What a read gave.
data Received
  = -- | bytes, never empty
    Bytes ByteString
  | -- | nothing within the time allowed
    Quiet
  | -- | the terminal is gone: end of file, or it hung up
    Closed
  deriving stock (Eq, Show)

-- | Read what the terminal has sent, waiting for it for at most this many
-- microseconds, or with 'Nothing' as long as it takes. Other threads run
-- while it waits. A limit of 0 or less is no poll: it reads nothing and
-- gives 'Quiet', even with bytes waiting. So a driver expires the decoder's
-- held bytes (D37) only after a positive wait gave 'Quiet'.
receive :: Tty -> Maybe Int -> IO Received
receive t limit = do
  ready <- case limit of
    Nothing -> True <$ threadWaitRead t.input
    Just us -> isJust <$> timeout (max 0 us) (threadWaitRead t.input)
  if not ready
    then pure Quiet
    else
      try @IOException (fdRead t.input 4096) >>= \case
        Right bs | not (BS.null bs) -> pure (Bytes bs)
        Right _ -> pure Closed
        Left e | hungUp e -> pure Closed
        Left e -> throwIO e

-- | Whether a read or a write failed because the terminal is gone for good:
-- it hung up (@EIO@), or nothing reads the pipe that stands in for it
-- (@EPIPE@). After any other error a later write may succeed.
hungUp :: IOException -> Bool
hungUp e = e.ioe_errno `elem` map (\(Errno n) -> Just n) [eIO, ePIPE]

-- | Read and decode the terminal until it is gone, and then return: a
-- driver's input thread. Each read's events are handed over with when they
-- were read. Bytes that may start a longer sequence wait this many
-- microseconds for the rest, and are then read as keys (D37).
listen :: Tty -> Int -> (Time -> [InputEvent] -> IO ()) -> Decoder -> IO ()
listen t escapeTimeout tell = go
  where
    go dec =
      try @IOException (receive t (if waiting dec then Just escapeTimeout else Nothing)) >>= \case
        Right (Bytes bs) -> next (decode bs dec)
        Right Quiet -> next (expire dec)
        Right Closed -> pass
        Left _ -> pass
    next (es, dec') = do
      at <- now
      tell at es
      go dec'

-- | Now, as the editor counts time: milliseconds on the monotonic clock.
now :: IO Time
now = millis . (`div` 1_000_000) <$> getMonotonicTimeNSec

-- | Probe the host ("Tendril.Term.Caps"): send the queries, and read until
-- DA1's reply comes or this many microseconds pass. Gives what the replies
-- said, every other event read meanwhile (keys typed ahead, and replies
-- after DA1's), in order, and the decoder after them, which may hold the
-- start of a sequence. The queries go through 'write': while the program is
-- stopped, or once raw mode is left, none is sent and none waited for.
probe :: Raw -> Int -> Decoder -> IO (Caps, [InputEvent], Decoder)
probe r limit d0 = do
  sent <- write r queries
  start <- getMonotonicTimeNSec
  let t = r.tty
      deadline = start + (if sent then fromIntegral (max 0 limit) * 1000 else 0)
      go caps evs d = do
        at <- getMonotonicTimeNSec
        let done = pure (caps, reverse evs, d)
        if complete caps || at >= deadline
          then done
          else
            receive t (Just (fromIntegral ((deadline - at) `div` 1000))) >>= \case
              Bytes bs -> do
                let (es, d') = decode bs d
                    (caps', evs') = foldl' take1 (caps, evs) es
                go caps' evs' d'
              Quiet -> done
              Closed -> done
      -- A reply that is to none of the queries (one to a query the caller
      -- sent before) is kept with the other events, not dropped.
      take1 (caps, evs) = \case
        e@(Reply reply)
          | not (complete caps) ->
              let caps' = heard reply caps
               in if caps' == caps then (caps, e : evs) else (caps', evs)
        e -> (caps, e : evs)
  go unknown [] d0
