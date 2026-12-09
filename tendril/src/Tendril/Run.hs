{-# LANGUAGE StrictData #-}

-- | The driver (DESIGN.md §5.8): 'LineEditor' on the host terminal, with the
-- keyboard as its only source of events. It is 'Tendril.Editor.step' and
-- 'Tendril.Editor.View.view' driven from the terminal, their requests
-- answered through the 'Completer' and 'History' effects, so there is one
-- editor, not two.
--
-- 'runLineEditor' owns the terminal while its body runs: raw mode
-- ("Tendril.Term.Tty"'s @withRaw@, which puts it back on any exit, around a
-- stop and on a fatal signal), the capability probe and the modes it turns
-- on, an input thread, a completer thread and the @SIGWINCH@ handler.
--
-- * __The input thread__ reads the terminal and decodes it
--   ("Tendril.Term.Input"), stamping each event with the time it was read.
--   Bytes that may start a longer sequence wait 'escapeTimeout' for the
--   rest, and are then read as keys ('Tendril.Term.Input.expire', D37). It
--   runs from the start to the end, so keys typed between two inputs wait
--   for the second, and keys typed after Enter go to the next input.
-- * __The completer thread__ answers 'WantCompletion' and 'WantHint',
--   through 'Completer'. A request still waiting when a newer one of its
--   kind comes is never asked, so a slow completer builds no backlog; an
--   answer comes back as an event, which 'Tendril.Editor.step' drops if
--   the text has moved on. Typing never waits for it.
-- * __The editor's thread__, the caller's, takes the events a burst at a
--   time, in order, steps the editor through each, answers 'WantHistory',
--   'Record' and 'WantValidity' at once, and draws one frame for the burst.
-- * __A commit__ ('Tendril.Effect.commit') may come from any thread: the
--   screen is behind a lock, and a commit erases the live region, prints
--   above it and draws it again ("Tendril.Term.Output"'s @commit@).
-- * __A resize__ (@SIGWINCH@, or the host's own report where it has one)
--   wakes the editor's thread, which reads the size, returns to the live
--   region's first row with "Tendril.Term.Output"'s @resized@ under the
--   'reflow' the settings say, and draws at the new width. A burst of
--   signals read together is one resize.
-- * __After a stop__ (@withRaw@'s), the live region is drawn whole where the
--   cursor is, since the shell has drawn over where it was.
--
-- What the standalone editor does not do: it has none of the application's
-- own commands ('RunApp'), and no external editor: 'EditExternally' is
-- never answered, so the input stays as it is (M6.13). A validator that
-- says 'NotReady' is asked again when Enter's verdict is wanted, and taken
-- as 'Complete' if it still cannot say, since nothing here would make it
-- ready.
module Tendril.Run
  ( Settings (..),
    defaultSettings,
    runLineEditor,
  )
where

import Control.Concurrent (forkIO, killThread)
import Control.Concurrent.MVar (modifyMVar_)
import Control.Concurrent.STM (TQueue, flushTQueue, newTQueueIO, readTQueue, retry, unGetTQueue, writeTQueue)
import Control.Exception (IOException, SomeAsyncException, bracket, evaluate, mask_, throwIO, try)
import Data.ByteString qualified as BS
import Effectful (Eff, IOE, Limit (..), Persistence (..), UnliftStrategy (..), withEffToIO, (:>))
import Effectful.Dispatch.Dynamic (interpret)
import Effectful.Exception (onException)
import GHC.Clock (getMonotonicTimeNSec)
import Tendril.Editor (Answer (..), EditorInput (..), EditorState, Plugins (..), Request (..), Revision, Time, Validity (..), defaultPlugins, editor, millis, step)
import Tendril.Editor.View (Theme (..), defaultTheme, submitted, view)
import Tendril.Editor.View qualified as View
import Tendril.Effect (Completer, History, LineEditor (..), PromptSpec (..), ReadResult (..), completions, recall, remember, suggestion)
import Tendril.Keymap.Emacs (emacs)
import Tendril.Render.Doc (Doc)
import Tendril.Render.Grid (Grid)
import Tendril.Render.Layout (layout)
import Tendril.Term.Caps (modes, widthMode)
import Tendril.Term.Caps qualified as Caps
import Tendril.Term.Input (Decoder, InputEvent (..), Size (..), decode, decoder, expire, waiting)
import Tendril.Term.Output (Reflow (..), Region, Sync, frame, region, resized)
import Tendril.Term.Output qualified as Output
import Tendril.Term.Tty (Raw, Received (..), Tty, onResize, probe, receive, size, stdTty, useModes, withRaw, write)
import Tendril.Text.Buffer (Buffer)
import Tendril.Text.Units (Offset, Unit (..), offset)
import Tendril.Text.Width (WidthMode)

-- | How the editor runs.
data Settings = Settings
  { -- | The terminal.
    tty :: Tty,
    -- | The editor to start from, with its keymap ('Tendril.Editor.editor').
    -- It runs none of the application's own commands, so its keymap binds
    -- none. Each input after the first starts from where the one before
    -- left it, with its kill ring and registers.
    initial :: EditorState Void,
    -- | The fast plug-ins.
    plugins :: Plugins,
    -- | How the live region looks. Each input's prompt replaces the
    -- theme's.
    theme :: Theme,
    -- | How long bytes that may start a longer sequence wait for the rest
    -- before they are read as keys (a lone ESC is Escape), in microseconds.
    escapeTimeout :: Int,
    -- | How long the startup probe waits for the host's answers, in
    -- microseconds. A host that answers DA1 ends it sooner.
    probeTimeout :: Int,
    -- | What the host does to its rows when it becomes narrower.
    reflow :: Reflow
  }

-- | Standard input and output, the Emacs keymap, the default plug-ins and
-- theme, a 50 ms escape timeout, a probe of at most 500 ms, and a host that
-- rewraps its rows, as most do (xterm does not: 'Truncates').
defaultSettings :: Settings
defaultSettings =
  Settings
    { tty = stdTty,
      initial = editor emacs,
      plugins = defaultPlugins,
      theme = defaultTheme,
      escapeTimeout = 50_000,
      probeTimeout = 500_000,
      reflow = Rewraps
    }

-- | What the editor's thread is told.
data Event
  = -- | Something the host sent, and when it was read.
    Input Time InputEvent
  | -- | The completer's answer.
    Answered Answer
  | -- | @SIGWINCH@: the size may have changed.
    Winch
  | -- | The terminal is gone.
    Gone

-- | The completer's requests not yet asked: the newest of each kind.
data Wanted = Wanted
  { wantedCompletion :: Maybe (Revision, Buffer, Offset 'CodePoint),
    wantedHint :: Maybe (Revision, Buffer)
  }

-- | No request waiting.
nothingWanted :: Wanted
nothingWanted = Wanted {wantedCompletion = Nothing, wantedHint = Nothing}

-- | What is on the host, behind the lock.
data Screen = Screen
  { -- | what has been drawn of the live region
    drawn :: Region,
    -- | the live region, while an input is read
    live :: Maybe Doc,
    -- | the host's width and height
    wide :: Word,
    high :: Word
  }

-- | The editor's world.
data Driver = Driver
  { raw :: Raw,
    settings :: Settings,
    mode :: WidthMode,
    sync :: Sync,
    events :: TQueue Event,
    wanted :: TVar Wanted,
    screen :: MVar Screen,
    -- | the editor between inputs
    editorState :: IORef (EditorState Void),
    -- | the input being read: the editor as of the events not yet stepped,
    -- and those events, for an interrupted read to put back
    reading :: IORef (Maybe (EditorState Void, [Event]))
  }

-- | Run the line editor on the terminal the settings name, answering its
-- requests through the 'Completer' (on a thread of its own) and the
-- 'History'. The terminal is in raw mode for as long as the body runs, and
-- put back as it was however it ends.
--
-- Each 'ReadInput' draws its prompt where the cursor is, which should be at
-- the start of a row, and leaves the cursor at the start of the row below
-- the input it read, which stays on the screen as output does, with what the
-- prompt prints after it ('afterSubmit'). Between
-- inputs nothing is drawn; a 'Commit' then prints where the cursor is.
runLineEditor :: (IOE :> es, Completer :> es, History :> es) => Settings -> Eff (LineEditor : es) a -> Eff es a
runLineEditor cfg action = withEffToIO (ConcUnlift Persistent Unlimited) $ \unlift -> do
  events <- newTQueueIO
  wanted <- newTVarIO nothingWanted
  sz <- size cfg.tty
  screen <- newMVar Screen {drawn = region, live = Nothing, wide = maybe 80 (known 80 . (.columns)) sz, high = maybe 24 (known 24 . (.rows)) sz}
  editorState <- newIORef cfg.initial
  reading <- newIORef Nothing
  resume <- newIORef pass
  withRaw cfg.tty (join (readIORef resume)) $ \raw -> do
    (caps, early, dec) <- probe raw cfg.probeTimeout decoder
    useModes raw (modes caps)
    let d =
          Driver
            { raw,
              settings = cfg,
              mode = widthMode caps,
              sync = Caps.sync caps,
              events,
              wanted,
              screen,
              editorState,
              reading
            }
    writeIORef resume (resumed d)
    t0 <- now
    atomically (traverse_ (writeTQueue events . Input t0) early)
    bracket (forkIO (inputThread d dec)) killThread $ \_ ->
      bracket (forkIO (completerThread d unlift)) killThread $ \_ ->
        onResize (atomically (writeTQueue events Winch)) $
          unlift $
            (`interpret` action) $ \_ -> \case
              ReadInput spec -> readInput d cfg.theme {View.prompt = spec.prompt} spec.afterSubmit
              Commit doc -> liftIO (commitDoc d doc)
              Redraw -> liftIO (redrawLive d)

-- | Now, as the editor counts time: milliseconds on the monotonic clock.
now :: IO Time
now = millis . (`div` 1_000_000) <$> getMonotonicTimeNSec

-- * Threads

-- | Read and decode the terminal until it is gone.
inputThread :: Driver -> Decoder -> IO ()
inputThread d = go
  where
    go dec =
      try @IOException (receive d.settings.tty (if waiting dec then Just d.settings.escapeTimeout else Nothing)) >>= \case
        Right (Bytes bs) -> next (decode bs dec)
        Right Quiet -> next (expire dec)
        _ -> atomically (writeTQueue d.events Gone)
    next (es, dec') = do
      t <- now
      atomically (traverse_ (writeTQueue d.events . Input t) es)
      go dec'

-- | Answer the completer's requests, the newest of each kind, completions
-- first; the editor's thread drops one whose text has since changed. An
-- answer that fails is no answer; the editor goes on without it.
completerThread :: (Completer :> es) => Driver -> (forall r. Eff es r -> IO r) -> IO ()
completerThread d unlift = forever $ do
  ask <- atomically $ do
    w <- readTVar d.wanted
    case (w.wantedCompletion, w.wantedHint) of
      (Just (rev, b, at), _) -> do
        writeTVar d.wanted w {wantedCompletion = Nothing}
        pure (Completed rev <$> completions rev b at)
      (Nothing, Just (rev, b)) -> do
        writeTVar d.wanted w {wantedHint = Nothing}
        pure (Hinted rev <$> suggestion rev b)
      (Nothing, Nothing) -> retry
  try @SomeException (unlift ask) >>= \case
    Right a -> atomically (writeTQueue d.events (Answered a))
    Left e
      | Just (_ :: SomeAsyncException) <- fromException e -> throwIO e
      | otherwise -> pass

-- * Reading an input

-- | Read one input: the events a burst at a time, each stepped through the
-- editor and its requests answered, then one frame. A read an exception
-- ends ('interrupted') erases its input and leaves it to the next read. A
-- submitted input is printed with what the prompt prints after it, in one
-- draw (D46).
readInput :: (IOE :> es, History :> es) => Driver -> Theme -> (Text -> Maybe Doc) -> Eff es ReadResult
readInput d th after = do
  liftIO (resizeFromTty d)
  s0 <- readIORef d.editorState
  writeIORef d.reading (Just (s0, []))
  (liftIO (showLive d th s0) >> waitFor s0) `onException` liftIO (interrupted d)
  where
    p = d.settings.plugins
    -- The events taken are recorded before an exception can come between,
    -- so an interrupted read puts them back.
    waitFor s = do
      evs <- liftIO . mask_ $ do
        evs <- atomically ((:) <$> readTQueue d.events <*> flushTQueue d.events)
        evs <$ writeIORef d.reading (Just (s, evs))
      burst s evs
    -- Each event is recorded as not yet stepped until the next is reached,
    -- so one an exception interrupts is stepped again by the next read.
    burst s evs = writeIORef d.reading (Just (s, evs)) >> burstOf s evs
    burstOf s = \case
      [] -> do
        -- A request for a text since changed is not asked: its answer
        -- would be dropped as stale, and a slow completer would answer it
        -- before the request for the text there now.
        liftIO . atomically . modifyTVar' d.wanted $ \w ->
          w
            { wantedCompletion = mfilter (\(rev, _, _) -> rev == s.revision) w.wantedCompletion,
              wantedHint = mfilter ((== s.revision) . fst) w.wantedHint
            }
        liftIO (showLive d th s)
        waitFor s
      e : es -> case e of
        -- Gone stays on the queue: the input thread has ended, so every
        -- input after this one ends at once too.
        Gone -> finish s s Eof (Gone : es)
        Winch -> liftIO (resizeFromTty d) >> burst s es
        Input _ (Resize sz) -> liftIO (resizeTo d sz) >> burst s es
        Input t ev -> stepped t s (Host ev) es
        Answered a -> liftIO now >>= \t -> stepped t s (Answer a) es
    stepped t s i es = let (s', rs) = step p t i s in requests s s' rs es
    -- The requests one step made, in order; an answer given at once is
    -- stepped, and its own requests follow them. The state before the step
    -- is the input's last, drawn as it ends.
    requests before s rs es = case rs of
      [] -> burst s es
      r : more -> case r of
        Submit txt -> finish before s (Submitted txt) es
        EndInput -> finish before s Eof es
        Interrupt -> finish before s Interrupted es
        Record e -> remember e >> requests before s more es
        WantHistory q -> do
          hs <- recall q
          answerNow before s (Recalled q hs) more es
        WantValidity rev b ->
          let v = case p.validate rev b of
                NotReady -> Complete
                other -> other
           in answerNow before s (Validated rev v) more es
        WantCompletion rev b at -> do
          liftIO (atomically (modifyTVar' d.wanted (\w -> w {wantedCompletion = Just (rev, b, at)})))
          requests before s more es
        WantHint rev b -> do
          liftIO (atomically (modifyTVar' d.wanted (\w -> w {wantedHint = Just (rev, b)})))
          requests before s more es
        EditExternally {} -> requests before s more es
    answerNow before s a more es = do
      t <- liftIO now
      let (s', rs') = step p t (Answer a) s
      requests before s' (more <> rs') es
    -- The input is done: drawn as it was, the region released, and the
    -- events not yet stepped put back for the next input.
    finish before s result es = liftIO $ do
      -- What the prompt prints after a submitted input is the caller's, and
      -- is evaluated whole before the read is done: one that throws ends
      -- the read as any exception does, with the input kept, and none of
      -- it runs under the screen lock.
      below <- case result of
        Submitted txt -> evaluate (force (toList (after txt)))
        _ -> pure []
      mask_ $ finished before s result es below
    finished before s result es below = do
      writeIORef d.reading Nothing
      writeIORef d.editorState s
      atomically $ do
        traverse_ (unGetTQueue d.events) (reverse es)
        writeTVar d.wanted nothingWanted
      -- The input is printed whole, as a commit is, so that one taller
      -- than the screen is too: a frame would draw only the window it is
      -- scrolled to. What the prompt prints after a submitted input is in
      -- the same draw, under the lock, so no commit comes between (D46).
      draw d (withoutLive . commitScreen d (submitted d.mode p th before : below) Nothing)
      pure result

-- | A read an exception ended: the editor as of the events it had not
-- stepped, and those events, are put back for the next read, and the live
-- region is erased, leaving the cursor where it started, so that a commit
-- meanwhile prints there and the next read draws the input below it.
interrupted :: Driver -> IO ()
interrupted d = mask_ $ do
  readIORef d.reading
    >>= traverse_
      ( \(s, es) -> do
          writeIORef d.editorState s
          atomically (traverse_ (unGetTQueue d.events) (reverse es))
      )
  writeIORef d.reading Nothing
  atomically (writeTVar d.wanted nothingWanted)
  draw d $ \sc -> case sc.live of
    Nothing -> ("", sc)
    Just _ -> withoutLive (commitScreen d [] Nothing sc)

-- * The screen

-- | Draw the live region as the editor's state shows it.
showLive :: Driver -> Theme -> EditorState Void -> IO ()
showLive d th s = draw d $ \sc -> frameLive d sc {live = Just (view d.mode d.settings.plugins th s)}

-- | Change the screen and write what that takes, under the lock. The
-- terminal's size is read first, and a new one taken ('resizeScreen'), so
-- that a draw from any thread (a commit) is at the width the host has now,
-- even before the editor's thread has seen the resize. If the bytes cannot
-- be written (the program is stopped, or the terminal is gone), the region
-- is taken to have nothing drawn, and the next frame draws whole. A
-- terminal that is gone is the input thread's to report, so its write's
-- error is not thrown here.
draw :: Driver -> (Screen -> (ByteString, Screen)) -> IO ()
draw d f = modifyMVar_ d.screen $ \sc0 -> do
  sz <- size d.settings.tty
  let (gone, sc) = maybe ("", sc0) (resizeScreen d sc0) sz
      (bs, sc') = f sc
      out = gone <> bs
  ok <- if BS.null out then pure True else fromRight False <$> try @IOException (write d.raw out)
  pure (if ok then sc' else sc' {drawn = region})

-- | A document laid out at the screen's width.
lay :: Driver -> Screen -> Doc -> Grid
lay d sc = layout d.mode (offset sc.wide)

-- | Draw over what has been drawn of the live region: the bytes, and the
-- screen with the region they leave.
onRegion :: (Region -> (ByteString, Region)) -> Screen -> (ByteString, Screen)
onRegion f sc = let (bs, r) = f sc.drawn in (bs, sc {drawn = r})

-- | Documents printed above the live region ("Tendril.Term.Output"'s
-- @commit@), and then a live document drawn whole below them, if there is
-- one.
commitScreen :: Driver -> [Doc] -> Maybe Doc -> Screen -> (ByteString, Screen)
commitScreen d docs live sc = onRegion (Output.commit d.sync sc.high (map (lay d sc) docs) (lay d sc <$> live)) sc

-- | The screen with no live region, once an input is done.
withoutLive :: (ByteString, Screen) -> (ByteString, Screen)
withoutLive = second (\sc -> sc {live = Nothing})

-- | The live region's frame, if there is one.
frameLive :: Driver -> Screen -> (ByteString, Screen)
frameLive d sc = case sc.live of
  Just doc -> onRegion (frame d.sync sc.high (lay d sc doc)) sc
  Nothing -> ("", sc)

-- | Print a document above the live region, or where the cursor is.
commitDoc :: Driver -> Doc -> IO ()
commitDoc d doc = draw d $ \sc -> commitScreen d [doc] sc.live sc

-- | Draw the live region again, whole.
redrawLive :: Driver -> IO ()
redrawLive d = draw d $ \sc -> case sc.live of
  Nothing -> ("", sc)
  Just doc -> commitScreen d [] (Just doc) sc

-- | The host is this size now. A new width returns to the live region's
-- first row, wherever the host's reflow put it, so that the next frame
-- draws whole; a new height only changes the window the next frame draws.
-- A size of 0 is one the terminal does not say, and keeps the one before.
resizeScreen :: Driver -> Screen -> Size -> (ByteString, Screen)
resizeScreen d sc sz =
  let sc' = sc {wide = known sc.wide sz.columns, high = known sc.high sz.rows}
   in case sc.live of
        Just _ | sc'.wide /= sc.wide -> onRegion (resized d.settings.reflow sc'.wide) sc'
        _ -> ("", sc')

-- | Take a size the host reported in band ('resizeScreen'). It does not
-- draw: 'readInput' draws a frame after each burst.
resizeTo :: Driver -> Size -> IO ()
resizeTo d sz = draw d (\sc -> resizeScreen d sc sz)

-- | Read the terminal's size, and take it if it says one: 'draw' does, with
-- nothing else to draw.
resizeFromTty :: Driver -> IO ()
resizeFromTty d = draw d ("",)

-- | A width or height the terminal reports, or this one where it reports 0,
-- as a pseudo-terminal nobody has sized does.
known :: (Integral n) => Word -> n -> Word
known fallback n = if n == 0 then fallback else fromIntegral n

-- | Back from a stop: the shell has drawn where the live region was, so it
-- is drawn whole where the cursor is.
resumed :: Driver -> IO ()
resumed d = draw d $ \sc -> frameLive d sc {drawn = region}
