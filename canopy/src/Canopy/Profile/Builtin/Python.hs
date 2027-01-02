{-# LANGUAGE MultilineStrings #-}

-- | Python's REPL (DESIGN.md §7.2): the interpreter that canopy was given, on a
-- bootstrap in place of its own REPL, which draws its prompt again at each key.
--
-- The bootstrap reads its inputs from the side channel, so the terminal is the
-- running program's alone (D26), and marks each prompt, output and status.
module Canopy.Profile.Builtin.Python
  ( python,
  )
where

import Canopy.Child.Model (Launch (..))
import Canopy.Profile (Detector (..), Profile (..), ProfileName (..), isProgram)
import Canopy.Session.Echo (EchoPolicy (..))
import Canopy.Session.Submit (SubmitStyle (..))
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8

-- | Python 3, alone or with a script to run first (@python3 -i FILE@).
python :: Profile
python =
  Profile
    { name = ProfileName "python",
      detect = RunsProgram "python" : map HasFile ["pyproject.toml", "setup.py"],
      command = Just ("python3", []),
      launch = \l -> do
        guard (not (isProgram "python2" l.program))
        (options, script) <- interpreter l.arguments
        -- It says to start python's own REPL once the bootstrap ends, which
        -- marks no prompt, and whose end would start it again.
        let env = filter ((/= "PYTHONINSPECT") . fst) l.environment
        pure l {arguments = options <> ["-c", bootstrap] <> script, environment = env, sideChannel = True},
      setup = Nothing,
      refuse = const Nothing,
      submit = Channel,
      echoes = NoEcho,
      recognise = Nothing
    }

-- | The interpreter's own options, without @-i@, and the script with its
-- arguments, if the command starts a REPL: one with no script, or with @-i@
-- before it. 'Nothing' for one that only runs something, and for what the
-- bootstrap does not do (@-i@ with @-c@ or @-m@).
--
-- >>> interpreter ["-qi", "-W", "error", "a.py", "-x"]
-- Just (["-q","-W","error"],["a.py","-x"])
-- >>> map interpreter [["a.py"], ["-m", "http.server"], ["--version"], ["-"]]
-- [Nothing,Nothing,Nothing,Nothing]
interpreter :: [ByteString] -> Maybe ([ByteString], [ByteString])
interpreter = go False []
  where
    go i seen = \case
      [] -> Just (reverse seen, [])
      a : as -> case BS8.uncons a of
        Just ('-', cluster) | not (BS.null cluster) -> do
          (has, kept, takesNext) <- flags cluster
          let now = ["-" <> kept | not (BS.null kept)] <> seen
          case as of
            v : rest | takesNext -> go (i || has) (v : now) rest
            _ -> guard (not takesNext) >> go (i || has) now as
        _ -> (reverse seen, a : as) <$ guard (i && a /= "-")
    -- Whether one of them is @-i@, the others, and whether the last takes the
    -- next argument.
    flags fs = case BS8.uncons fs of
      Nothing -> Just (False, "", False)
      Just ('i', rest) -> (\(_, kept, n) -> (True, kept, n)) <$> flags rest
      Just (f, rest)
        | f `elem` ['W', 'X'] -> Just (False, fs, BS.null rest)
        | BS8.elem f "bBdEIOPqRsSuvx" -> (\(i, kept, n) -> (i, BS8.cons f kept, n)) <$> flags rest
        | otherwise -> Nothing

-- | The REPL, which is the whole of @-c@'s program, and leaves no name of its
-- own in @__main__@. What it does as python's REPLs do:
--
-- * only the last statement of an input shows its value, as PyREPL has it;
-- * an input that is not finished gets a prompt for more, and is then ended as
--   at the basic REPL, by a blank line. One that came whole needs none;
-- * @PYTHONSTARTUP@, the banner (but for @-q@), @sys.ps1@ and @sys.ps2@,
--   @sys.excepthook@, and @sys.last_value@ for @pdb.pm()@.
--
-- @SIGINT@ interrupts only a wait for an input or a running one: otherwise it is
-- noted, so that a frame is never read in part and every output's end is marked.
-- An input already sent when a wait is interrupted was sent before the C-c, and
-- is dropped, and one that is being compiled is not run. Once the program exits it
-- interrupts again, since python may wait for its threads. What another signal's
-- handler raises in a wait is shown, and ends an unfinished input.
--
-- At the end of its inputs it ends the prompt's row, and marks what the program
-- writes at its exit as output: that may be a question (§6.4).
--
-- @readline@ is blocked, so that a program's @input()@ reads the terminal's own
-- lines (§6.4); what no program read of them is discarded at each prompt.
bootstrap :: ByteString
bootstrap =
  """
  def canopy():
      import __future__, ast, codeop, linecache, os, select, signal, sys, warnings
      try:
          import termios
      except ImportError:
          termios = None
      main = sys.modules["__main__"].__dict__
      del main["canopy"]
      here = sys._getframe().f_code.co_filename
      sys.modules["readline"] = None
      os.set_inheritable(3, False)
      tty = os.dup(1)
      future = 0
      for f in __future__.all_feature_names:
          future |= getattr(__future__, f).compiler_flag

      def out(text):
          for f in (sys.stdout, sys.stderr):
              try:
                  f.flush()
              except Exception:
                  pass
          data = text.encode("utf-8", "replace")
          while data:
              data = data[os.write(tty, data):]

      def mark(what):
          return "\\033]133;" + what + "\\007"

      theirs = signal.getsignal(signal.SIGINT)
      pressed = []

      def noted(*_):
          pressed.append(True)

      def hold():
          nonlocal theirs
          now = signal.getsignal(signal.SIGINT)
          if now is not noted:
              theirs = now
              signal.signal(signal.SIGINT, noted)

      def release():
          signal.signal(signal.SIGINT, signal.default_int_handler if theirs is None else theirs)

      def during(act):
          try:
              release()
              return act()
          finally:
              hold()

      def frame():
          size = b""
          while not size.endswith(b"\\n"):
              c = os.read(3, 1)
              if not c:
                  return None
              size += c
          left, parts = int(size), []
          while left:
              part = os.read(3, min(left, 65536))
              if not part:
                  return None
              parts.append(part)
              left -= len(part)
          return b"".join(parts).decode("utf-8", "replace")

      def show(error):
          hold()
          tb = error.__traceback__
          while tb and tb.tb_frame.f_code.co_filename == here:
              tb = tb.tb_next
          error = error.with_traceback(tb)
          sys.last_exc = sys.last_value = error
          sys.last_type, sys.last_traceback = type(error), tb
          try:
              during(lambda: sys.excepthook(type(error), error, tb))
          except SystemExit:
              release()
              raise
          except BaseException as e:
              hold()
              sys.__excepthook__(type(e), e, e.__traceback__)

      def load(path):
          with open(path, "rb") as f:
              code = compile(f.read(), path, "exec", 0, True)
          exec(code, main)

      def finished(source, name, whole):
          with warnings.catch_warnings():
              warnings.simplefilter("ignore")
              try:
                  if codeop.compile_command(source, name, "exec"):
                      if whole or not source.rpartition("\\n")[2].strip():
                          return True
                      last = compile(source, name, "exec", ast.PyCF_ONLY_AST, True).body[-1:]
                      return not any(hasattr(s, "body") or hasattr(s, "cases") for s in last)
              except Exception:
                  return True
              if not whole:
                  return False
              try:
                  return codeop.compile_command(source + "\\n", name, "exec") is not None
              except Exception:
                  return False

      def run(source, name):
          nonlocal future_on
          linecache.cache[name] = (len(source), None, [l + "\\n" for l in source.split("\\n")], name)
          codes = []
          try:
              body = compile(source, name, "exec", future_on | ast.PyCF_ONLY_AST, True).body
              for s in body:
                  if s is body[-1]:
                      code = compile(ast.Interactive([s]), name, "single", future_on, True)
                  else:
                      code = compile(ast.Module([s], []), name, "exec", future_on, True)
                  future_on |= code.co_flags & future
                  codes.append(code)
          except Exception as e:
              show(e)
              return 2

          def go():
              if pressed:
                  raise KeyboardInterrupt
              for code in codes:
                  exec(code, main)

          try:
              during(go)
          except SystemExit:
              release()
              raise
          except BaseException as e:
              show(e)
              return 1
          return 0

      future_on = 0
      script = sys.argv[1:]
      sys.argv = script or [""]
      for name, prompt in (("ps1", ">>> "), ("ps2", "... ")):
          if not hasattr(sys, name):
              setattr(sys, name, prompt)
      if script:
          if not (sys.flags.isolated or getattr(sys.flags, "safe_path", False)):
              sys.path[0] = os.path.dirname(os.path.abspath(script[0]))
      elif not sys.flags.quiet:
          out("Python %s on %s\\n" % (sys.version, sys.platform))
      first = script[0] if script else None if sys.flags.ignore_environment else os.environ.get("PYTHONSTARTUP")
      if first:
          main["__file__"] = first
          try:
              during(lambda: load(first))
          except BaseException as e:
              show(e)
          if not script:
              main.pop("__file__", None)

      lines, count = [], 0
      while True:
          try:
              hold()
              if termios and not lines:
                  try:
                      termios.tcflush(0, termios.TCIFLUSH)
                  except (termios.error, OSError):
                      pass
              try:
                  prompt = str(sys.ps2 if lines else sys.ps1)
              except Exception:
                  prompt = "... " if lines else ">>> "
              out(mark("A;k=s" if lines else "A") + prompt + mark("B"))
              del pressed[:]
              try:
                  during(lambda: select.select([3], [], []))
              except KeyboardInterrupt:
                  hold()
                  pressed.append(True)
                  if not select.select([3], [], [], 0)[0]:
                      lines = []
                      out("\\nKeyboardInterrupt\\n")
                      continue
              except Exception as e:
                  hold()
                  out("\\n")
                  show(e)
                  if not select.select([3], [], [], 0)[0]:
                      lines = []
                      continue
              text = frame()
              if text is None:
                  out("\\n" + mark("C"))
                  break
              if pressed:
                  lines = []
                  out("\\nKeyboardInterrupt\\n")
                  continue
              lines.append(text)
              source, name = "\\n".join(lines), "<python-input-%d>" % count
              out("\\n")
              if not finished(source, name, len(lines) == 1):
                  continue
              lines = []
              count += 1
              out(mark("C"))
              status = run(source, name)
              out(mark("D;%d" % status))
          except KeyboardInterrupt:
              lines = []
      release()

  canopy()
  """
