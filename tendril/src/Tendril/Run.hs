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
--   screen ("Tendril.Term.Screen") is behind a lock, and a commit erases the live region, prints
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
import Control.Concurrent.STM (TQueue, flushTQueue, newTQueueIO, readTQueue, retry, unGetTQueue, writeTQueue)
import Control.Exception (SomeAsyncException, bracket, evaluate, mask_, throwIO, try)
import Effectful (Eff, IOE, Limit (..), Persistence (..), UnliftStrategy (..), withEffToIO, (:>))
import Effectful.Dispatch.Dynamic (interpret)
import Effectful.Exception (onException)
import Tendril.Editor (Answer (..), EditorInput (..), EditorState, Plugins (..), Request (..), Revision, Time, defaultPlugins, editor, step, verdict)
import Tendril.Editor.View (Theme (..), defaultTheme, submitted, view)
import Tendril.Editor.View qualified as View
import Tendril.Effect (Completer, History, LineEditor (..), PromptSpec (..), ReadResult (..), completions, recall, remember, suggestion)
import Tendril.Keymap.Emacs (emacs)
import Tendril.Render.Doc (Doc)
import Tendril.Term.Caps (modes)
import Tendril.Term.Caps qualified as Caps
import Tendril.Term.Input (InputEvent (..), decoder)
import Tendril.Term.Output (Reflow (..))
import Tendril.Term.Screen (Display (..), Screen, newScreen)
import Tendril.Term.Screen qualified as Screen
import Tendril.Term.Tty (Tty, listen, now, onResize, probe, size, stdTty, useModes, withRaw, write)
import Tendril.Text.Buffer (Buffer)
import Tendril.Text.Units (Offset, Unit (..))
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

-- | The editor's world.
data Driver = Driver
  { settings :: Settings,
    mode :: WidthMode,
    events :: TQueue Event,
    wanted :: TVar Wanted,
    screen :: Screen,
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
  editorState <- newIORef cfg.initial
  reading <- newIORef Nothing
  resume <- newIORef pass
  withRaw cfg.tty (join (readIORef resume)) $ \raw -> do
    (caps, early, dec) <- probe raw cfg.probeTimeout decoder
    useModes raw (modes caps)
    screen <- newScreen Display {measure = size cfg.tty, send = write raw, widthMode = Caps.widthMode caps, sync = Caps.sync caps, reflow = cfg.reflow}
    writeIORef resume (Screen.overdrawn screen)
    let d =
          Driver
            { settings = cfg,
              mode = Caps.widthMode caps,
              events,
              wanted,
              screen,
              editorState,
              reading
            }
    t0 <- now
    let tell t = atomically . traverse_ (writeTQueue events . Input t)
    tell t0 early
    bracket (forkIO (listen cfg.tty cfg.escapeTimeout tell dec >> atomically (writeTQueue events Gone))) killThread $ \_ ->
      bracket (forkIO (completerThread d unlift)) killThread $ \_ ->
        onResize (atomically (writeTQueue events Winch)) $
          unlift $
            (`interpret` action) $ \_ -> \case
              ReadInput spec -> readInput d cfg.theme {View.prompt = spec.prompt} spec.afterSubmit
              Commit doc -> liftIO (Screen.commit d.screen [doc])
              Redraw -> liftIO (Screen.redraw d.screen)

-- * Threads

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
        -- It only wakes the loop: the draw after the burst reads the size.
        Winch -> burst s es
        Input _ (Resize sz) -> liftIO (Screen.resize d.screen sz) >> burst s es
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
        WantValidity rev b -> answerNow before s (Validated rev (verdict p rev b)) more es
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
      Screen.release d.screen (submitted d.mode p th before : below)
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
  Screen.draw d.screen Nothing

-- | Draw the live region as the editor's state shows it.
showLive :: Driver -> Theme -> EditorState Void -> IO ()
showLive d th s = Screen.draw d.screen (Just (view d.mode d.settings.plugins th s))
