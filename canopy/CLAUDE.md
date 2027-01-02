# canopy

The application (`DESIGN.md` §6–§9): the library `Canopy.*`, the `canopy` executable, `canopy-test`,
and `canopy-e2e`, which runs nightly against real REPLs and is empty until M3. The pure core
(`Canopy.App.{Model,Update,Event,Command,View}`) may not import the IO subsystems (§2.6 rule 4), and
of `Ghostty.Effectful.**` it sees only the plain-value modules (rule 2, D25). `canopy --version`
still prints each component's version, M0's check that every package edge is wired. The C0
vocabulary is in: `Canopy.Units` (spaces and positions) and `Canopy.Optics`. The library and
`canopy-test` compile with `effectful-plugin`, so `use #count` needs no type. `zoomMaybe`'s action
sees only its target, so it names nothing (D48).

- **The app core is `update :: Event -> Model -> (Model, [Command])`** (§1.4, §6.4, M3.4), total
  over every event, terminal event and editor request: `Canopy.App.Update` has no `_ ->` or bare
  variable alternative, which `lint/check-wildcards.py` checks. Name every constructor. It steps
  tendril's `step` and turns each `Request` into a `Command`. The model holds no handle; the
  child's terminal emulator is `Canopy.App.Interpret`'s (D25).
- **The loop is `Canopy.App.Run.eventLoop`**, whose row has neither `IOE` nor `Concurrent` (§4.6):
  keep it so. It reads and draws through `Canopy.App.Host`'s `Host` (D50), which draws through
  `Tendril.Term.Screen`, as tendril's own driver does, on a drawing thread of its own (D52: `Draw` returns
  before the frame is on the host); a command reports what
  it found by returning events, never by writing to the queue the loop drains, which could block
  the owner. `runHostScripted` with `runChildScripted` runs a whole session in a test
  (`Test.Canopy.App.Run`).

- **Blocks and framing** (§7.3, M3.5). The core feeds the child's terminal a slice at a time, each
  ending at an OSC 133 mark, around an erase, at a hold's start or at 16 KiB (`Canopy.Session.Frame.cut`, D51,
  D53), and the next only on `Fed`: a command a mark asks for sees the terminal as it was at the mark, so
  never feed a read whole. Rows that scroll out are captured after each slice and told as `Scrolled`; the core
  decides whether they are output. The scrollback limit stays in bytes and above a slice's rows (`holdRows`,
  §12.2). The commit
  watermark is the one tracked ref, in `Canopy.App.Interpret`'s `State`; the core moves it and captures
  from it by command. A block is a `BlockId` in the model and its content in `Canopy.Session.Store`.
- **Submission and input focus** (§6.4, §7.5, M3.7). `Canopy.Session.Submit.sending` says what an input is sent as.
  Anything that waits for a mark needs a way out by the quiet timer (`WatchQuiet`, `Quiet`, D54): add its case to
  `wentQuiet`, and to `outputTaken` if it may wait in a state that sets no timer. What is typed for the running
  program is no input: it goes through neither the queue, the history nor a completer, and `keepSecret` drops
  masked text that is not entered. `Started`, `AwaitingEditor` and `Exiting` have a focus too (`Typing`), since a
  wrapper or an exit handler may ask. Ask `inputFocus`, never `Busy` alone. In a scripted session a burst of no events (`[]`) rings the alarms.
- **The echo of an input is not output** (§7.4, M3.8, D55). `Canopy.Session.Echo` says what is expected, and
  `awaitsEcho` when: a slice then also ends at each line's end, `ReadEcho` reads the terminal there, and the end
  of the echo makes the submission `Echoed`, which is a derived `C`. A test's fake child that echoes should write
  `input\r\n` as a real one does; what does not match stays in the block. `Child.sendUnechoed` is for a profile
  that says `CookedChild`: never clear the echo of a child canopy knows nothing about.
- **`Canopy.Profile`** (§7.1) gains each field with the step that uses it. A new built-in goes in
  `Canopy.Profile.Builtin.builtins`; a command selects by its program's name, never by the project, and `launch`
  gives `Nothing` for one that starts no REPL, which `generic` then runs.
- **The built-in REPLs** (§7.2, M3.9, D56). `Builtin.Ghci`'s `setup` is typed at its own first prompt (`AwaitingEditor`,
  then `SettingUp`, whose output is hidden unless it fails). `Builtin.Python` is a bootstrap in a `MultilineStrings`
  literal: a backslash meant for python is written twice, and nothing may raise `KeyboardInterrupt` outside its
  `during`, or a frame is read in part. `Test.Canopy.Profile.Repls` runs both for real, so the suite needs `python3` and
  `ghci` on the `PATH`.

- **The child's PTY is `Canopy.Child.Pty`** (§6.2, M3.2), over the C shim in `cbits/canopy_pty.c`
  and `include/canopy_pty.h`; `Canopy.Ffi.Pty` is the only module that marshals its pointers
  (§2.6 rule 3, §10.6). The child is spawned, never forked, with every signal at its default, an
  empty mask, and only fds 0–2 (and 3 for a side channel) open: GHC's runtime holds a descriptor
  without `O_CLOEXEC`, so the shim closes the rest, which needs glibc 2.34. The child is reaped once its
  pidfd turns readable, through GHC's IO manager (no OS thread per child), and each spawn sets an
  ignored `SIGCHLD` back to its default. Every use of the master or channel goes
  through the PTY's `Guard`, which `close` waits on; the kill goes through a pidfd (Linux 5.3).
  Reads go through `canopy_pty_read` into a buffer the PTY keeps, returning the errno, not
  through unix's `fdRead` (§12.3).
- A `Launch`'s arguments and environment are raw bytes (M3.5, §6.3). A `ByteString` literal keeps only
  a character's low eight bits, so write a non-ASCII one with `encodeUtf8`.
- **The child as an effect is `Canopy.Child`** (§6.3, M3.3, D28, D49). `runChildPty` gives each
  child a reader and two writer threads and calls its sink only from them, never the caller's: the
  owner must be able to drain the queue the sink fills while a write waits. The terminal and the side
  channel have a writer each, and `interrupt` cuts the terminal's short and signals through the master
  (`TIOCSIG`), so Ctrl-C never waits behind what the child is not reading: never send it as a byte
  with `send`. A sink that throws closes the child. Its plain values are
  in `Canopy.Child.Model`, the only module of `Canopy.Child.**` the pure core may import.
  `runChildScripted` is pure and fails on anything its script did not expect.
- `Test.Canopy.App.Screen` draws whole sessions on a headless ghostty host: its goldens, in `test/golden/`, are
  the host's screen after each frame. It has the capture properties too, so the suite runs at CI's fixed seed.
- `canopy-fake-repl` (`fake-repl/`) is an echo REPL framed by OSC 133, on `canopy-test`'s `PATH`
  through `build-tool-depends`. A test's text sent to a terminal is echoed by the line discipline
  whenever it reads it, which may be inside the REPL's own writes, so tests do not count
  replies in the output of a child that is sent more while it writes.
- **`canopy-bench`** gates allocation for its `Child` group only (`--only All.canopy.Child`).
  `Throughput` allocates by the number of reads the kernel gives, so it is reported, not gated.
- `Test.Canopy.Child.Pty` runs real children (`sh`, `cat`, `stty`, `sleep`) and reads what the
  kernel holds about them from `/proc`. A child's descriptors are read only once it has said it
  runs (the dynamic loader holds its libraries open until then), and never of GNU `cat`, which
  opens a pipe of its own for `splice`.
