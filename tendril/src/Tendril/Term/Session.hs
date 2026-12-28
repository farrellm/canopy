-- | The host terminal, opened for a driver (DESIGN.md §5.7, §5.8): raw mode,
-- the probe, the modes it turns on, and a "Tendril.Term.Screen" that is
-- drawn again after a stop. "Tendril.Run" starts with it, and so does an
-- application with an event loop of its own.
module Tendril.Term.Session
  ( withScreen,
  )
where

import Tendril.Term.Caps (Caps, modes)
import Tendril.Term.Caps qualified as Caps
import Tendril.Term.Input (Decoder, InputEvent, decoder)
import Tendril.Term.Output (Reflow)
import Tendril.Term.Screen (Display (..), Screen, newScreen, overdrawn)
import Tendril.Term.Tty (Tty, probe, size, useModes, withRaw, write)

-- | Run the body with the terminal in raw mode ("Tendril.Term.Tty"'s
-- @withRaw@), probed for at most this many microseconds, with the modes the
-- probe found turned on, and nothing drawn on its screen. The body is also
-- given what was typed during the probe, to take before anything it reads,
-- and the decoder to go on reading with (@listen@).
--
-- After each return from a stop the live region is drawn again, and then the
-- action is run, on a signal handler's thread. A stop may come before there
-- is a screen, and then only the action is run.
withScreen :: Tty -> Int -> Reflow -> IO () -> (Caps -> Screen -> [InputEvent] -> Decoder -> IO a) -> IO a
withScreen t probeTimeout how returned body = do
  resume <- newIORef pass
  withRaw t (join (readIORef resume) >> returned) $ \raw -> do
    (caps, early, dec) <- probe raw probeTimeout decoder
    useModes raw (modes caps)
    screen <- newScreen Display {measure = size t, send = write raw, widthMode = Caps.widthMode caps, sync = Caps.sync caps, reflow = how}
    writeIORef resume (overdrawn screen)
    body caps screen early dec
