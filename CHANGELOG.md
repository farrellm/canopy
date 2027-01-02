# Changelog

Written as changes land, not at release (DESIGN.md §2.9).

## Unreleased

### Design

- DESIGN.md D23–D26 and PLAN.md, from a review of both before M2 and M3 start. A block's content is
  captured as it is committed, into canopy's own store, so a later `clear`, `reset` or pruning
  cannot reach it, and one tracked ref (the commit watermark) replaces a pair for each block (D23,
  §7.3). What must redraw an earlier block (selection, expanding a fold, transcript search) is a
  transient view on the host's alternate screen, since committed rows cannot be repainted; this
  answers D-deferred-4 in part (D24, §8.4). tendril's editor is one pure `step`, with fast plug-ins
  as pure functions and slow ones as requests answered by revision-tagged inputs, and no signature
  returns an `Async` (D25, §5.5, §5.8, §10.3). A profile with a bootstrap submits on a side channel
  (fd 3), and `Busy` carries an input focus, so a running program can be answered (D26, §6.4, §7.5).
  PLAN.md: the editor core moves ahead of the widgets and the driver (M2.11–M2.14), a transcript-view
  step is M3.13 (the two after it move down one), and M6.10's snapshots are optional.
- §2.6: `Canopy.App.View` joins the pure core (rule 4), and the core sees only ghostty's plain-value
  modules (rule 2). hlint unions the allow-lists of rules that match one module, so rule 2 spells
  out canopy's subtrees without the core. Fixtures `GhosttyTerminalFromUpdate`,
  `GhosttyRenderFromView`, `ChildFromView` (reported) and `GhosttyCellFromView`,
  `GhosttyEventFromEvent`, `GhosttyTerminalFromInterpret` (allowed).
- DESIGN.md D27–D32 and D-deferred-12, and PLAN.md, from the rest of that review:
  - Built-in profiles' highlight queries are their grammar repositories' own at the pin, and
    canopy writes the indent and text-object ones; Helix's collection is loadable, never vendored
    (D27, §9.1). CI builds the pinned grammars from M4.9, which now adds the pins table.
  - No write blocks the owner thread: each child and language server has a writer thread (D28,
    §1.4, §6.3). The spawn resets signal dispositions and the mask, since GHC's runtime ignores
    `SIGPIPE` and the child would inherit that (§6.2).
  - `tree-sitter-effectful`: each loaded grammar has a type of its own, an edited tree carries its
    edited source, the pure queries take no deadline and report an exceeded limit, and reads that
    hold C memory use `unsafePerformIO` under `bracket` (D29, §5B).
  - Every type parameter that carries a guarantee has a nominal role, in place of an hlint ban on
    `coerce` (D30, §10.1). A `Supports` token is for one server session (§10.3).
  - `Paging Primary` keeps the inline display and starts only after the quiet timer, so haskeline
    going raw before its prompt does not flip the host's screen; the host's modes follow the
    child's while it pages (D31, §8.6).
  - A hidden query in flight is a state, and a block has a status (D32, §6.4, §7.3, §9.3).
  - §4.6's static argument is the loop's signature, not the concrete row.
  - PLAN.md: M4's exit moves from M4.12 to M4.16, with goldens; D-deferred-10 is answered at M3.10
    and confirmed at M4.9, so canopy has one regex engine; a throughput spike at M3.6; steps for
    profile detection, themes, result references, node and julia in the nightly e2e, and a release
    build (M7.3); an HLS probe opens M5.
  - Stale text: the introduction, §2.8 step 1, §2.1's dependency table, §8.5's cleaning rule,
    PLAN.md's header and M1.6's note, and the root `CLAUDE.md`.

### M3: canopy

- Setup, and the python and ghci profiles (M3.9, DESIGN.md §7.1, §7.2, §7.5, §14.2, D56):
  - `canopy python3` runs python on a bootstrap that takes each input whole, on a side channel. The terminal is the
    running program's, and each input has an exact status. Several statements can be pasted at once.
  - `canopy ghci`, `canopy cabal repl`, `canopy stack ghci` and `canopy ghc --interactive` set ghci's prompts up, unseen
    unless that fails. Several lines go between `:{` and `:}`, and `:set prompt` is refused.
  - `canopy` alone starts `cabal repl` in a cabal project and `python3` in a python one.
  - A command of such a program that starts no REPL (`python3 script.py`, `cabal build`) runs as any other does.
  - C-d at the prompt of a child with a side channel closes that (`Child`'s `EndSubmissions`).
  - A profile's `Custom` submission style chooses a style by the input.
  - An input too deep for python to compile no longer ends its REPL (regression 189), and C-c ends its wait for
    threads at the exit (regression 190), also after C-d (regression 191). C-c while an input is compiled keeps it from
    running.
  - Commands before an input of several lines are sent to ghci apart from it, and an input's own `:{` is not put
    between others (regression 192). `ghci -e` and `ghci --version` are run as any other program (regression 193).
  - What a python signal handler raises at the prompt is shown, and no longer ends the REPL (regression 194). A
    `PYTHONSTARTUP` file that uses `__file__` runs (regression 195).
  - An input that the profile refuses is not queued before the child has started either (regression 196).
  - `:unset prompt` is refused as `:set prompt` is (regression 197). An input after C-d has closed the side channel is
    said not to be sent, and no write fails (regression 198).
  - `PYTHONINSPECT` no longer starts python's own REPL after the bootstrap (regression 199).
  - What a child asks before its first prompt can be answered, as `stack ghci` asks for the main module (regression
    200), and so can what a python exit handler asks after C-d (regression 201). `ChildState` has `Exiting`, and it and
    `Starting` carry an input focus. So a program that marks no prompt, such as `canopy python3 script.py`, can be typed
    to as well.
- Echo suppression (M3.8, DESIGN.md §7.3, §7.4, §14.2, D55):
  - `Canopy.Session.Echo`: a REPL that marks only its prompts, as ghci does, no longer has its echo of each input
    in the input's output, on the screen or in its block. The echo is found by its text on the child's terminal, or
    by what the profile says that the child's line editor ends an input with.
  - A profile says how its child echoes (`NoEcho`, `CookedChild`, `ChildEditorEchoes`). One that reads cooked lines
    is sent them unechoed, and a line too long for it is refused with a notice.
  - A later line of an input of several has the line as its block's input.
  - Regression 175: a prompt drawn again before the child had read the input, by one that marks only its prompts
    or after a blank input, ended the input and sent the next queued one early.
  - Regression 176: on a busy machine an unechoed text was echoed, one time in five.
  - Regression 177: a paste that ends in a blank line, which bash draws twice, is one input still.
  - Regression 178: a line that wrote nothing, sent among others, printed a blank one.
  - Regression 179: the end of a later unechoed line, echoed while the one before it ran, was a blank line of that
    one's output.
  - Regression 180: a line whose echo came at a continuation prompt was not counted as read, so the next queued input
    waited, and what the last one wrote was lost where it scrolled away.
  - Regression 181: after a prompt drawn again and an echo not found, the text of a prompt for more of the input was
    taken for part of its echo, which was then not found either.
  - Regression 182: output was lost after an echo that ended in a line feed and then a carriage return.
  - Regression 183: a paste that ends in a blank line, which bash draws twice with its prompt between, was taken to
    have ended once the child was quiet, though it still ran, and the next queued input was sent.
  - Regression 184: a later line's echo that was longer than the screen was printed.
  - Regression 185: an echo was not found at a prompt for more of an input whose end the child does not mark.
  - Regression 186: what a background job wrote at a prompt whose end the child does not mark was lost when an input
    was sent.
  - Regression 187: what a program wrote before a question was not printed while it waited for the answer, where it
    had scrolled away and might have been an echo.
  - Regression 188: thousands of blank lines from a child that echoes nothing held canopy up for seconds.
- Submission, queueing and input focus (M3.7, DESIGN.md §6.4, §7.3, §7.5, D54):
  - `Canopy.Session.Submit`: a profile says how an input is sent (`Lines`, `Bracketed`, `Wrapped`,
    `BlankLineTerminated`, `Custom`, `Channel`). The generic one pastes, in brackets, whenever the child's line
    editor takes a paste, so an input of several lines is one submission in bash, zsh and python. A line sent to
    the terminal ends in a carriage return, as Enter does, where it was a line feed.
  - A running program can be typed to. When it stops in the middle of a row, or turns its echo off, the prompt
    becomes `input> ` or `hidden> `, and what is entered goes to it at once, in no history. `C-x o` switches by hand.
    A password is drawn as stars, and dropped if the program stops asking.
    `Tendril.Editor.View` draws it (`viewMasked`), and `Tendril.Editor`'s `discardSince` drops it.
  - Inputs that wait for the child are dimmed.
  - A child that writes nothing for 100 ms has gone quiet, which ends the waits below without a mark
    (`Canopy.Child`'s `settings` reads its terminal then). `Canopy.App.Host` has an alarm for each purpose.
  - An input queued behind one of several lines, or entered at a prompt between them, waits until they are read, and
    has its own output and status (regression 157). One sent where such lines are still unread leaves them counted,
    so that no output is left out of every block (regression 158).
  - Inputs typed before the first prompt of bash with Ghostty's integration no longer have each other's output
    (regression 159).
  - An input queued behind a C-d that zsh answers with no mark goes out, where it waited until C-c (regression 160),
    and one entered just after a C-d waits for its answer (regression 162).
  - C-c at a prompt with lines of an input still to read interrupts the child (regression 161).
  - A history search opened while a password is typed does not show it (regression 163), and undo does not bring back
    one that was deleted once the program stops asking (regression 164), nor a yank one that was killed or put in a
    register (regression 170).
  - An input queued behind one of several lines goes out once the child is quiet also where those were sent at its
    first prompt (regression 165), and waits for them too where one of them is continued (regression 166).
  - A password is masked also in a shell that marks its commands' ends and not their starts (regression 167), also at
    a prompt that reads keys, as sudo's with `pwfeedback` does, if the shell gives the command a process group
    (regression 169).
  - The quiet timer of the output before an input does not ring for that input (regression 168).
  - An input queued for bash is pasted if its line editor takes a paste at the prompt's start: the terminal's settings
    were told only after the prompt, so it could go out line by line (regression 171).
  - From a child that marks only its prompts' starts, output before a line that is continued is kept, also where the
    input was entered before the first prompt (regression 172), and so is that of a later line that C-c interrupts
    (regression 173).
  - The prompt stops saying `hidden> ` once a program has taken a password, also if it then writes nothing
    (regression 174).
- The view (M3.6, DESIGN.md §7.3, §8.3, §12.2, D52, D53): a running block's output is shown as it comes, so a
  progress bar animates in place, and is printed into the host's scrollback, once, as it scrolls out of the
  child's screen or the block ends. A block longer than the child's scrollback keeps its start. Synchronized
  output is drawn when it ends, or after a second. Output in no block (a banner, a job's notice, a program that
  marks nothing) is printed too. Frames are at least 8 ms apart and drawn by a thread of their own, so a slow
  host holds back neither keys nor `C-c`. 100 MB of output takes about twice raw `cat`, from six times as first
  built (§12.3). `canopy-test` has screen goldens and properties, and runs at CI's fixed seed.
  - An input that waits for the child is printed when it is sent, after the output of the inputs before it,
    where it was printed above that output when it was entered (regression 142).
  - A prompt after a program cleared the screen is a new one, where a child that marks only its prompts was
    left busy, inside a shell that marks its output (regression 143).
  - A prompt that holds the end-of-command mark, drawn again, no longer ends the block of the input just sent
    and sends the next one early (regression 144).
  - A wide character that wraps between two captured pieces of a block is in it once (regression 145).
  - A program that clears the screen inside synchronized output keeps its rows on the host until the output
    ends, where a frame drawn meanwhile had none of them (regression 146).
  - A later line of an input of several, from a child that marks only its prompts, has the start of its output
    in its block when that is longer than the screen (regression 148).
  - What a program writes after it clears the screen is on a line of its own in its block, also when a line that
    had scrolled away in part was cleared (regression 149).
  - A line of output that scrolls away in parts is one line on the host, where each part ended in a line break:
    its start is held back until it ends, or 1 MiB of it waits (`Canopy.Session.Line`, regression 150).
  - The output of an input that was queued is shown as it comes also from a child that marks only its prompts'
    starts, where none of it was shown until the next prompt (regression 151).
  - A background job's output that scrolls the prompt away is printed also from a child that marks no prompt's
    end, as kitty's shell integration does not, where all of it was lost (regression 152).
  - What a program writes after it clears the screen with a selective erase (`CSI ? J`, `CSI ? 2 J`) is in its
    block and on the host, where it could be missing from both (regression 153).
  - A full-screen program that ends inside synchronized output no longer has its rows drawn as the block's
    output until that ends (regression 154).
  - A line erased with a direct colour that equals an entry of the palette is drawn in that colour, where it was
    drawn in the host's theme. `Cell.erased` (`ghostty-effectful`) says which colour a cell was erased with, as
    the program named it (regression 155).
  - A palette colour that a program changes inside synchronized output is not seen until that ends (regression 156).
  - A resize while the host takes no bytes no longer holds the loop, and `C-c`, until it does (regression 147).
- Profiles, framing and blocks (M3.5, DESIGN.md §6.4, §7.1, §7.3, D51): `Canopy.Profile` (what selects a
  profile, what it starts, how it reads a block's status) and the generic one;
  `Canopy.Session.Block` and `.Store`, a session's blocks, each with its input, its output captured
  from the child's terminal and its status; and `Canopy.Session.Frame`, which cuts the child's output at
  its OSC 133 marks, so that a block is captured as it was at its end whatever follows in the same read.
  `canopy` with no program runs the project's REPL, once a built-in profile has one.
  - A prompt that a shell draws again no longer sends a queued input early, from a child that marks its
    output (regression 119).
  - An unfinished input's next line is sent at the continuation prompt, where it waited for a primary
    prompt that could not come, and C-c there interrupts the child (regression 120).
  - `HasFile "*.cabal"` no longer matches a directory's `.cabal`, which would have made every directory
    under a cabal user's home a cabal project (regression 121).
  - The later lines of a shell's primary prompt, which bash and zsh mark as they do a continuation
    prompt, no longer make the next input the end of an unfinished one (regression 122).
  - A comment or a syntax error, for which a shell that marks its output marks none, no longer leaves
    the child busy and later inputs unsent: a prompt on a later row is a new one (regression 123).
  - A prompt whose start is marked twice, as Ghostty's bash integration does, no longer ends the block
    of an input queued before it and sends the next one early (regression 124).
  - Nor does it when the terminal echoes that input between the two marks, which puts the second on a
    lower row (regression 125).
  - The last line of a shell's primary prompt, drawn again just after an input was sent, no longer asks
    for more of that input and sends the next one as part of it (regression 126).
  - The later lines of an input of several have their output kept where the child does not mark its
    start: it was in no block (regression 127).
  - C-c reaches a child that asks for more of the last line of an input of several, where an earlier line
    was continued too, and a last line that marks no start has its block there (regression 128).
  - Nor is the output lost of a later line that the child exits in, where it does not mark its start
    (regression 129).
  - An input submitted at a continuation prompt, while the child has lines of an earlier one to read, no
    longer makes it forget them: the next input went out early, as more of the same one, and C-c did not
    reach a last line that was unfinished (regression 130).
  - A comment or a syntax error no longer leaves the child busy, and later inputs unsent, after a program
    killed on the alternate screen left it on (regression 131).
  - An unfinished input sent from the queue no longer hangs a child that never marks a prompt's end, as
    kitty's shell integration does not: its continuation prompt was taken for part of the primary one
    (regression 132).
  - An input queued after C-d is no longer sent with it at a continuation prompt, and recorded as more of
    the input that the C-d ended: it waits for the child's next prompt (regression 133).
  - An unfinished input's next line is sent at a continuation prompt on the alternate screen, which a
    killed program can leave on, where it waited until C-c (regression 134).
- The child's arguments and environment are bytes (M3.5, DESIGN.md §6.3): `Launch` holds them as
  `ByteString`, and `Canopy.Cli` reads both raw. A byte that is not UTF-8 reached the child as
  U+FFFD; it now reaches it unchanged (regression 118).
- The app core and shell (M3.4, DESIGN.md §1.4, §6.4, D50): `Canopy.App.Event`, `.Command`,
  `.Model` (`ChildState` with `InputFocus`), `.Update` and a first `.View` (the editor's live
  region); `Canopy.App.Host`, the loop's host terminal as an effect, on a terminal or scripted;
  `Canopy.App.Interpret`, which carries out commands against the child's terminal emulator;
  `Canopy.App.Run`, the event loop (no `IOE`, no `Concurrent`) and the session's feeders on one
  bounded queue; and `Canopy.Cli`, so `canopy PROGRAM ARGS…` runs a REPL and exits as it did
  (`--version` keeps M0's line). A child is at a prompt at OSC 133's `A` until M3.5's framing;
  inputs submitted meanwhile are queued. `lint/check-wildcards.py` rejects a catch-all alternative
  in `Canopy.App.Update` (§10.4), with fixtures, and CI runs it; `Canopy.App.Host` joins §2.6 rule
  4 (fixtures `HostFromUpdate`, `HostFromInterpret`). `Canopy.Optics` loses `zoomMaybe'`, which
  nothing needed (D48).
- M3.4's review, each with a regression case; `Test.Canopy.App.Session` runs the `canopy` executable
  itself on a pseudo-terminal:
  - More keys in one read, or typed ahead of the probe, than the event queue holds (1024) hung the
    keyboard for good, or ended canopy: they were queued in one transaction, which could never
    commit. Each is now queued in its own (regression 108).
  - Back from a stop, the live region was not drawn again, and the next key was drawn as a change
    to a region the shell had drawn over. It is now drawn whole (regression 109).
  - C-d after inputs still queued reached the child before them, so the child exited and they were
    lost. It now waits its turn in the queue (`Queued`, regression 110).
  - A host resize to a size the terminal does not say (0) set the child's terminal to it; it now
    keeps the size before, as the drawing does (regression 111).
  - In the C locale every character of the child's arguments and environment outside ASCII was lost;
    they are now read as UTF-8 whatever the locale (regression 112). Bytes that are not UTF-8 still
    became U+FFFD, since `Launch` held `Text` (fixed since, regression 118).
  - `+RTS` options meant for the child, and `GHCRTS`, were taken by canopy's own runtime. It now
    takes none (`-rtsopts=ignoreAll`, regression 113).
  - A submitted input was printed, then drawn again as the live region before the next frame erased
    it, so at the bottom of the screen one of many rows scrolled the host by as many again and left
    them blank. A commit now leaves the live region to the frame after it (regression 114).
  - A host resize between canopy's reading of the size and its `SIGWINCH` handler left the child at
    the old size until the next one. The handler is now installed first. The window is a few
    instructions, which a test cannot arrange, so it has no regression case.
  - C-d typed before the child's terminal had reported its settings, as one typed while canopy
    probes the host is, was dropped. It is now sent as a new terminal's end-of-file character, `^D`
    (regression 115).
  - Two host resizes close together could be told in the wrong order, each `SIGWINCH` being handled
    on a thread of its own, which left the child at the older size until the next one. A signal
    now only sets a flag, and the loop's host reads the size, once for however many came. A test
    cannot arrange the order, so it has no regression case.
  - C-c did nothing while a later line of an input of several ran: the prompt after the first line
    was taken as the end of the whole input. An output's start (OSC 133's `C`) now makes the child
    busy again (regression 116). A child that sends only `A` and `B` still has this until M3.8.
  - Back from a stop with its output a pipe (`canopy ghci | tee log`), which has no size, the live
    region was not drawn again until the next key. The loop now wakes whatever the size
    (regression 117).
  - An input submitted as canopy was being stopped was sent to the child but never printed: the
    terminal refuses writes then, and the commit was dropped. The next draw now prints it. The
    window is the stop's own, which a test cannot arrange, so it has no regression case.
- The child as an effect (M3.3, DESIGN.md §6.3, D28, D49): `Canopy.Child`'s `Child` (`spawn`,
  `send`, `sendUnechoed`, `submit`, `resize`), its plain values in `Canopy.Child.Model`
  (`Launch`, `ChildId`, `SpawnError`, `ChildEvent`, `Termios`). `runChildPty` gives each child a
  reader, which hands each read to a sink with the terminal's settings when they changed, and a
  writer, which takes the writes from a queue in order, so no write is on the caller's thread and
  `sendUnechoed` is never interleaved with another; the sink is called only from those threads.
  `runChildScripted` plays scripts of output in reply to what it expects, and fails on anything
  else. `canopy-fake-repl`, an echo REPL framed by OSC 133 that reads lines or, with `--channel`,
  frames from fd 3, drives the real PTY path in `canopy-test`; a 1 MB send while the child floods
  a queue of one event does not deadlock. `Canopy.Child.Pty`'s `spawn` and `withPty` take a
  `Launch` and a size in place of `Spawn`, and gain `writeUnechoed`. A lint rule grants the pure
  core `Canopy.Child.Model` (fixtures `ChildModelFromEvent`, allowed, and `ChildEffectFromUpdate`,
  reported). The library gains `containers`, `effectful-th` and `stm`.
- `canopy-bench` (M3.3, DESIGN.md §12.3), gated in CI's step 8 for its `Child` group: a key's echo
  cost 16 KB, most of it unix's `fdRead`, a fresh pinned 4 KiB a read and an `IOException` for the
  `EAGAIN` before each wait. `readSome` now reads through a shim (`canopy_pty_read`) into a buffer
  the PTY keeps and gets the errno as a value: 4.8 KB a key, 26–33 µs from 48, and 1 MiB of output
  5.5 MB from 11 MB, 17 ms from 27. A settings read is 1.5 µs and 600 bytes, so it stays once a
  read. The output benchmark allocates by the kernel's reads, and is reported, not gated.
- `Termios`'s fields are strict (DESIGN.md §12.3), so settings kept or queued do not hold the
  `termios` they were read from: 2.5% less allocated a key. The baseline is regenerated, since the
  `termios` benchmark, which looks at one field, now pays for all six (800 bytes from 600).
- DESIGN.md §14.2: under load, text sent with `sendUnechoed` was echoed, since the line discipline
  reads a write after it returns and the restore came first; M3.8 must wait for the read. No
  regression number: M3.8 owns the fix, and M3.3's test checks only what follows.
- Fixed in M3.3's review (DESIGN.md §6.3): the reader said `Ended` before the child was forgotten
  and its writer stopped, so a write queued in between was taken, and its failure (`NoChannel`, or
  a write cut off by the hang-up) came after the child's last event. The reader now forgets the
  child and stops its writer before it closes the terminal, so the writer no longer drops
  `EBADF` as the sign of a closing terminal (regression 96).
- Fixed in M3.3's review (DESIGN.md §7.4, §14.2): `writeUnechoed` put `ECHO` back after its write
  even when the child had cleared it meanwhile, so a password typed next was shown. It now leaves
  the settings alone when `ICANON`, `ISIG`, `ECHO` or `ECHONL` is not as the write set it
  (regression 97). A child that clears only `ECHO`, as python's `getpass` does, is not told apart;
  that stays open for M3.8.
- Fixed in M3.3's review (DESIGN.md §6.3): the settings an unechoed write makes were reported as the
  child's when it wrote meanwhile, and not corrected until its next output, so a submission looked
  like a password prompt. `termios` now gives the child's own echo during the write (regression 98).
- Fixed in M3.3's review (DESIGN.md §6.3): a child whose terminal had hung up was forgotten before
  it was closed, so `runChildPty` could return with it still running, and call the sink with its
  `Ended` after. It now waits for such a child too (regression 99).
- Fixed in M3.3's review (DESIGN.md §6.3, D28): one writer thread served a child's terminal and its
  side channel in order, so Ctrl-C waited behind a submission larger than the pipe holds and never
  reached a child that was not reading it. Each now has a writer and a queue of its own; order holds
  within each, not between them (regression 100).
- Fixed in M3.3's review (DESIGN.md §6.3): a second exception while `runChildPty` waited for its
  children to exit ended the wait, leaving a child that ignores the hang-up running. The wait is now
  uninterruptible; the grace and the kill bound it (regression 101). A child whose terminal hung up
  just as the interpreter stopped could also have its grace cut short, since its reader was stopped
  first; the reader is now stopped only once the child has exited. That race has no test.
- Fixed in M3.3's review (DESIGN.md §6.2, §6.3, D28): Ctrl-C was a byte at the end of what was sent to
  the terminal, so it never reached a child with more than about 4 KB it was not reading.
  `Canopy.Child` gains `interrupt`, which drops what the child has not read and sends `SIGINT` to the
  foreground process group through the master (`TIOCSIG`), or the byte to a child that reads keys
  itself (regression 102). `Canopy.Child.Pty` gains `sendInterrupt` and `writeUntil`, and
  `writeUnechoed` takes what cuts it short. No `^C` is echoed.
- Fixed in M3.3's review (DESIGN.md §6.3): a sink that threw on a writer's event ended that writer
  alone, and what was sent to it after was lost, with no event to say so. The child is now closed, as
  it is when the sink throws in the reader (regression 103).
- Fixed in M3.3's review (DESIGN.md §6.2): `interrupt` left output that Ctrl-S had stopped stopped,
  which the interrupt character restarts, so the child was signalled and then blocked on its next
  write. The shim now types the start character first when `IXON` is on (regression 104).
- Fixed in M3.3's review (DESIGN.md §6.2): `interrupt` could cut a bracketed paste short and leave a
  child that reads keys itself inside it, where the interrupt's byte, and every later one, was text.
  The paste is now closed before the byte (`Canopy.Child.Paste`, regression 105).
- Fixed in M3.3's review (DESIGN.md §6.2): a bracketed paste's marker split between two writes to the
  terminal was missed, so an interrupt did not close a paste so begun, or closed one that had ended
  (regression 106).
- Fixed in M3.3's review (DESIGN.md §6.2): an interrupt of a terminal with `NOFLSH`, which keeps its
  input over the signal, left the paste it cut short open, so what was sent after was more of its
  text. The shim says whether the input was kept, and the paste is then closed (regression 107).

- The child's pseudo-terminal (M3.2, DESIGN.md §6.2): `Canopy.Child.Pty` over a C shim behind
  `Canopy.Ffi.Pty`. `posix_openpt` with `IUTF8` and the launch's size, and `posix_spawnp` with
  `SETSID` (the child leads a session whose controlling terminal is the slave), every signal at
  its default and an empty mask, the launch's directory and whole environment, and a pipe as fd 3
  when asked for (§7.5). The master and the channel are nonblocking, and `readSome`, `writeAll`
  and `writeChannel` wait on them through GHC's IO manager. `close` hangs the terminal up and
  kills a child that outlives a second; a thread reaps it (`awaitExit`, `exitStatus`). `termios`
  reads `ICANON`, `ECHO`, `ECHONL`, `ISIG`, `VINTR` and `VEOF` from the master. Tests against
  real children read the session, controlling terminal, descriptors, signal masks and directory
  from `/proc`; `canopy-test` is now `-threaded`, and the library gains `bytestring` and `unix`.
- Fixed in M3.2, found by its descriptor test: every child inherited a pipe GHC's runtime holds
  without `O_CLOEXEC`. The spawn now closes every descriptor above the child's own
  (`posix_spawn_file_actions_addclosefrom_np`, glibc 2.34) (DESIGN.md §6.2; regression 90).
- Fixed in M3.2's review (DESIGN.md §6.2, §14.2):
  - With `SIGCHLD` ignored, which survives `exec`, the kernel reaped the child, and `awaitExit`
    and `close` waited for every child and then threw `ECHILD`. The spawn sets an ignored
    `SIGCHLD` back to its default and clears `SA_NOCLDWAIT` (regression 91).
  - A read, write, `resize` or `termios` after `close`, or one past its wait when `close` ran,
    used whatever was given the master's or the channel's descriptor number next. Every use now
    holds `close` off until it ends, and none begins after; each throws `EBADF` then (regression
    92). A `readSome` waiting when `close` runs returns `Nothing`, where it threw the IO manager's
    exception (regression 93).
  - `close` killed by pid, and the reaper may have reaped the child, whose pid another process may
    then have, just before. It kills through a pidfd taken at the spawn (Linux 5.3). No regression
    number: the window is between the timeout firing and the kill, which a test cannot arrange
    (§11.1).
  - `spawn` was not masked, so an asynchronous exception just after the child started left its
    descriptors open and it unreaped. No regression number: the window is a few instructions
    (§11.1).
  - `canopy_pty_spawn` was an unsafe foreign call, and `posix_spawnp` searches `PATH` and waits for
    the child's `exec`, so a slow one held every Haskell thread at the next GC. It is safe. No
    regression number: a test cannot make an `exec` slow on demand (§11.1).
  - `readSome` would have thrown at a read of nothing, which unix's `fdRead` reports as an EOF
    error; it returns `Nothing`. No regression number: a Linux master reads `EIO` once hung up,
    never nothing, so no test reaches it.
  - An asynchronous exception in `close`'s second of grace left a child that ignores `SIGHUP`
    running, and a second `close` waited for it for good; one just before the descriptors were
    closed left them open. `close` is masked, and kills the child when it is interrupted
    (regression 94).
  - `argv[0]` went through `Text`, so a byte of the program's path that is not valid in canopy's
    locale (any non-ASCII one under `LC_ALL=C`) reached the child as U+FFFD, and a virtual
    environment's python, which finds itself by `argv[0]`, ran outside it. The shim's binding gives
    the child the path it executes (regression 95).
- Fixed in M3.2's CI: `tendril-test`'s "the probe reads the replies, and keeps the keys typed
  ahead" sent a key in a second write after DA1's reply and expected the probe to keep it, but the
  probe stops once DA1 answers, so on a loaded runner the key came after it. The key now travels in
  the replies' write, and a key sent after the probe is checked to be left for `receive`. No
  regression number: the bug was the test's, and forcing the delay reproduced CI's failure.
- DESIGN.md §6.2: a child is reaped through its pidfd, which turns readable when it exits and which
  a thread waits for through GHC's IO manager, then a `waitpid` with `WNOHANG`. It was a blocking
  `waitpid`, one OS thread for each child's whole life. Waiting and killing now share the one
  handle, which the reaper closes after the reap under the kill's lock. A test spawns 16 children
  and checks that the OS threads do not grow with them (they went from 7 to 23 before).
- DESIGN.md §6.2 and §14.2: GHC's runtime does not ignore `SIGPIPE` (at 9.12.4 it catches it with an
  empty handler, which `exec` resets), so the reason for resetting signals and the mask is what
  canopy itself inherited and the spawning thread's mask; two ✗ rows record both findings, and
  the open musl check gains `addclosefrom_np`.

- `Canopy.Units` and `Canopy.Optics`, canopy's C0 vocabulary (M3.1, DESIGN.md §2.7, §10.1).
  `Canopy.Units` re-exports tendril's units and adds the coordinate spaces: `Space`, an abstract
  `Line space` and `Pos space u`, read by record dot and updated by labels that keep its space and
  unit, every parameter nominal (D30), with tests that a coercion of a line's or a position's space
  or unit does not type-check. `Canopy.Optics` is `use`, `.=`, `%=`, `zoomMaybe` and
  `zoomMaybe'` over effectful's static local state. Effectful's `:>` cannot infer the state from a
  label, so `canopy` compiles with `effectful-plugin`, and `use #count` needs no type (D48). The
  plugin gave a bare `get` in a zoomed action the outer state, before the inner one's label was
  solved, so `zoomMaybe`'s action is rank-2 and sees only its target. `zoomMaybe'`, whose action
  may change the whole state, takes its state's type as a required argument,
  `zoomMaybe' (type Model) …`, and its action names the state of each operation. `canopy` gains its `optics` and `effectful-plugin`
  dependencies.

### M2: tendril

- `Tendril.Term.Screen.enqueue` (M3.6, DESIGN.md §5.8, D53): documents, or output already in VT, for the next
  draw to print, in one write with it. `Tendril.Term.Output.commit` takes `Printed` pieces: `Cells` or `Verbatim`.
- `Tendril.Term.Screen` (M3.6, DESIGN.md §5.8, D50): what a driver has drawn on the host, behind a lock.
  `Tendril.Run` and canopy's host both draw through it, where canopy had a copy. They also share
  `Tendril.Term.Tty`'s `listen`, the input thread's loop, `Tendril.Term.Session`'s `withScreen`, which
  opens the terminal, and `Tendril.Editor`'s `verdict`.
  - A commit made while the program is being stopped is printed on the return, where it was lost
    (regression 135).
  - Back from a stop in which the host's width changed, the shell's output above the cursor is no longer
    erased (regression 136).
  - Back from a stop, the live region is drawn once, where the handlers of the stop and of `SIGCONT` each
    drew it, the second after the first on the same row (regression 137).
  - A size only the host's in-band report says reached canopy's child and not its screen, which stayed at
    80 by 24. `Screen`'s `hostSize` is now the one size, and canopy tells its child that (regression 138).
  - An in-band report older than the size the terminal has now was taken over it until the next draw, which
    erased the live region to draw it at the old width. What is measured now wins, and a report fills in
    only what is not (regression 139).
  - A size measured in cells alone keeps the pixels the in-band report gave for the same columns and rows,
    which canopy's child was told as 0 (regression 140).
  - A commit to a terminal that is gone (`EIO`, `EPIPE`) is dropped, where each was kept and laid out again
    by every later one, so a program that outlived its terminal grew without bound (regression 141).
  - `hostSize` and `resize` do not wait for a draw that is being written (regression 147).
- `scripts/gen-unicode-tables.py` writes `Tendril.Text.Unicode.Tables` from the UCD at 18.0.0,
  libghostty-vt 1.0.0's version (its uucode's copies are byte-identical to unicode.org's, whose sums
  the script pins): each code point's `Grapheme_Cluster_Break`, `Indic_Conjunct_Break`,
  `Extended_Pictographic`, whether it is an emoji variation base, and its width by libghostty-vt's
  rule (uucode's `wcwidth` and ghostty's fold of it), which needs General_Category,
  Default_Ignorable and Emoji_Modifier beside East Asian Width (DESIGN.md §5.3). Two stages of bytes
  in `ByteString` literals, read with `indexMaybe`. The generator also writes a digest of each
  property over every code point, which `tendril-test` recomputes through the lookups; CI runs the
  script with `--check`, with the UCD files cached. A probe of `width` against libghostty's
  `codepointWidth` agreed on all 1,114,112 code points (§14.2); M2.3 makes it a test (M2.1).
- T0 text (M2.2): `Tendril.Text.Units` (`Offset (u :: Unit)`, abstract, no `Num`, nominal role,
  with a test that a coercion between units does not type-check), `Tendril.Text.Grapheme`
  (segmentation, tested on the 853 cases of the UCD's `GraphemeBreakTest.txt`, which the generator
  now writes into the test suite: 851 pass as written, and the two with a skin tone after a letter
  with the tailoring's break before it), `Tendril.Text.Width` (a text's cells with grapheme-cluster
  mode on or off) and `Tendril.Text.Buffer` (a `text-rope` rope with total conversions between
  bytes, UTF-16 units, code points and clusters). Clusters follow libghostty-vt's two tailorings of
  UAX #29, found by a probe against its `graphemes`: an emoji modifier continues only a modifier
  base, and a VS15 or VS16 after anything but a variation base is invisible to the rules (D33,
  DESIGN.md §5.3). The tables gain `zeroWidthInCluster`, `emojiModifier` and
  `emojiModifierBase`. The first QuickCheck properties (unit round trips, clusters, widths), and
  CI runs `tendril-test` with the fixed `QUICKCHECK_SEED` again.
- The width oracle (M2.3, DESIGN.md §11.2): `tendril-test` holds `Tendril.Text.Unicode.Tables.width`
  against libghostty-vt's `codepointWidth` on all 1,114,112 code points, and tendril's clusters,
  their widths and a text's width in grapheme-cluster mode against its `graphemes`, on a corpus
  (ZWJ sequences, flags and a tag sequence, combining marks, Indic conjuncts, Hangul, variation
  selectors, skin tones) and on 100,000 generated texts without controls. All agree; a broken VS15
  rule fails both the corpus and the property.
- T1 editing (M2.4, DESIGN.md §5.4): `Tendril.Edit.Command` (`Command app m`, indexed by
  `ModeKind`, with a nominal role and a test that a coercion between modes does not type-check;
  `EditState`; `apply`), `.Motion` (clusters, words, line ends, lines up and down with a goal
  column, the buffer's ends), `.KillRing` (consecutive kills join; yank and yank-pop), `.Selection`
  (Emacs's mark and region) and `.Register`. `apply` returns `Nothing` for the editor's commands
  (undo, history, accepting, `App`). `Tendril.Text.Units` gains `Range`, and `Tendril.Text.Buffer`
  gains `replace`, `slice`, the clusters and boundaries near an offset, and line ends.
- D-deferred-13 answered (D34, DESIGN.md §5.3): the cursor and anchor are code point offsets kept
  on cluster boundaries, which a property holds over random command sequences. A boundary is found
  by segmenting from the nearest code point after which the segmenter's state is independent of the
  text before it (`Tendril.Text.Grapheme.resume`), never from the buffer's start. §5.5's requests
  and `enclosing` take code point offsets. The buffer's rope is built in chunks of at most 4,096
  code points: one chunk made each edit near the end of a 1 MiB paste cost 0.17–8 ms, and chunked
  they cost 0.4–52 µs.
- `tendril-bench` (DESIGN.md §12.3) measures one command in a 1 MiB paste, and the grapheme
  conversion the editor no longer makes on a keystroke (143–151 ms). CI's step 8 gates its
  allocation against `tendril/bench/baseline/ghc-9.12.4.csv`.
- Fixed in review of M2.4, each with a numbered regression case:
  - A yank-pop moved the newest entry to the back of the kill ring, so a kill after yank-pops went
    in front of a reordered ring. The ring now keeps a yank pointer, as Emacs's does (regression 19;
    DESIGN.md §5.4).
  - A kill of nothing ended a run of kills and left the selection active. It now does neither
    (regression 20).
  - A copy of an empty selection put an empty entry on the kill ring, so the next yank inserted
    nothing. It now adds none (regression 21).
  - A `KillSelection` with nothing selected ended a run of kills. It is now a kill of nothing, which
    does not (regression 22).
  - `clustersBefore` inside a long cluster of code points that each resume (a run of Hangul L)
    stepped back one code point at a time, segmenting to the end each time: quadratic. It now steps
    back twice as far each time (regression 23). `restart` reads only the new part of each doubled
    window, and a `Buffer` literal is chunked like `fromText`'s.
  - The editor's commands left a run of kills and a yank's claim on a yank-pop in place, and
    `EditState` is abstract, so the editor could not end them. `Tendril.Edit.Command.interrupt`
    does, and the editor calls it after each of its commands (regression 24).
- Also changed in that review:
  - `KillSelection` no longer has a direction: it can only follow a kill as a kill of nothing,
    since every kill ends the selection (DESIGN.md §5.4).
  - `Tendril.Text.Buffer.fromRope` is removed. Nothing used it, and it made a buffer whose rope
    skipped the chunking.
  - A vertical motion that cannot move keeps the goal it was given, so it no longer holds the old
    buffer in an unevaluated column.
  - `clustersBefore` segments 32 code points at a time after the nearest cluster, so a word back
    allocates 24–34% less. The bench baseline is regenerated for it (DESIGN.md §12.3).
  - Kill finds its motion's target once, and `Tendril.Text.Buffer` exports `clusterEnd`.
- The undo tree (M2.5, DESIGN.md §5.4, D35): `Tendril.Edit.Undo`'s `Undoable` is an `EditState`
  with its tree, and `edit` runs a command on both, running `Undo` and `Redo` itself. A step keeps
  two snapshots of the persistent rope, before its first edit and after its last. Typing one
  cluster at a time and single-cluster deletions back or on coalesce within a second
  (`coalesceWindow`), unless a motion, an undo or an editor's command came between; time is an
  argument (`Time`). An undo puts back the cursor from before the step, a redo from after it.
  `earlier` and `later` walk every step in the order it was made, so branches stay reachable.
  Properties: undo and redo are inverses, an undo puts back the text and cursor from before the
  step, every step is reached in order, and the cursor stays on a boundary.
- `Tendril.Edit.Command`: `EditState` gains `version`, which a command bumps only when it changes
  the text, so the undo tree and the editor's revision (§5.5) need not compare texts; an insertion
  of the same text over itself (a yank-pop round a ring of one) no longer counts as one. `Snapshot`,
  `snapshot` and `restore` let the undo tree put a text and cursor back without breaking the
  boundary invariant; `restore` also ends a run of kills and a yank's claim on a yank-pop.
- Keymaps (M2.6, DESIGN.md §5.4, D36): `Tendril.Keymap` has `KeyChord`, a logical key and its
  modifiers in one normal form (a character key's chord holds the character typed, and shift only where it has no case),
  and `Trie`, where no bound sequence is a prefix of another: `follow` and `walk` find `Bound`,
  `Prefix` or `Unbound`, `bind` replaces what is in its way, and `conflicts` lists each binding a later one replaced.
  `typed` is the text a chord no binding takes types. `Keymap app m` is a trie of `Command app m`,
  so its mode is checked at compile time and no coercion changes it. `Tendril.Keymap.Emacs.emacs`
  binds Emacs's keys (readline's C-u, shift-select, Emacs 28's undo-redo on `C-?` and `C-M-_`,
  `C-x C-e`) for every command so far; Up and C-p move a line, and the editor will recall history
  where they cannot, and end input on C-d with an empty input.
  Properties: a binding is found where it was made, its prefixes wait for more, and `conflicts` is
  what a list model of the live bindings drops. Tests: the Emacs keymap has no conflicts and no binding that starts
  with a printable chord, and binding a vi normal-mode command into it does not type-check.
- Fixed in review of M2.6, each with a numbered regression case:
  - `describe` put super before shift (`s-S-<left>`), where Emacs's order puts shift first
    (`S-s-<left>`) (regression 25).
  - `describe` wrote Ctrl-Shift-A as `C-A`, which Emacs reads as `C-a`. It now writes `C-S-a`
    (regression 26).
  - `chord` kept a control character, so `key (Char '\t')` was not `key Tab` and `typed` gave it
    as text. `chord` now takes Tab, CR, ESC and DEL to their keys and any other C0 character to its
    letter with ctrl, and `typed` gives no control character (regression 27).
  - `M-_` was bound to `Redo` for Emacs's `C-?`, but Emacs 28 binds undo-redo to `C-?` and `C-M-_`
    only. `M-_` is unbound and `C-?` is `Redo` (regression 28).
  - `chord` dropped shift from every character key, so a decoder given the unshifted key with
    shift lost it: Ctrl+Shift+/ as `'/'` with ctrl and shift was `C-/` (Undo, not Redo), and Shift+a
    as `'a'` typed "a". `chord` now applies shift to a letter with a case and keeps it on any other
    character (`C-S-/`), and a chord that holds shift types nothing (regression 29).
  - `describe` wrote Enter, Tab, Backspace and Escape with ctrl, shift or super as `C-DEL`, `S-RET`,
    which Emacs reads as other keys. They are now `C-<backspace>`, `S-<return>`; alone or with alt
    they stay `RET`, `TAB`, `DEL`, `ESC`, which Emacs translates them to (regression 30).
  - `typed` gave a surrogate as text, which became U+FFFD. It now gives nothing (regression 31).
- Also changed in that review:
  - `conflicts` comes from the fold that builds the trie, so it cannot disagree with `bind`: it
    lists each binding a later one replaced, not every clashing pair, and a binding already
    replaced is not listed again. It is still empty exactly when no two bindings clash.
  - The `conflicts` property's oracle copied the implementation, so it could not fail. It is now a
    list model of the live bindings, with properties that each binding is in the keymap or in
    `conflicts` once, and that `conflicts` is empty exactly when no two sequences clash.
  - Many terminals send C-Backspace as C-h's byte, so there `C-<backspace>` deletes a cluster, and
    `M-DEL` is the word's kill. DESIGN.md §5.4 and PLAN.md's M2.7 record it.
  - The Emacs keymap's test compares its bindings with the list, not just their count.
  - `keymapWithConflicts` gives the keymap and its conflicts from one fold, for a caller that wants
    both (M6.2's decoder), and `printableStarts` reports the bindings that start with a chord that
    types, which D36 rules out, as values.
  - `Tendril.Keymap`'s fold forces the trie at each step, so building a keymap leaves no chain of
    thunks. The mode test, built with deferred type errors, has a control that must type-check, so
    its negative cases cannot pass on an unrelated error.
  - Every `Key` constructor has Haddock.
- The host-input decoder (M2.7, DESIGN.md §5.7, D37): `Tendril.Term.Input` decodes host bytes to
  `InputEvent`s, incrementally and purely: legacy keys (C0 bytes as their named keys or ctrl
  letters, 0x08 as C-h, 0x7F as Backspace, an ESC prefix as alt), xterm's PC-style keys, SS3 and
  the application keypad, modifyOtherKeys, fixterms' and the kitty protocol's `CSI u` with every
  flag (events, alternate keys, all keys as escapes, associated text), bracketed paste, SGR and
  SGR-pixel mouse, focus, in-band resize, and the replies `Tendril.Term.Caps` will ask for (DA1,
  DA2, DECRPM, kitty flags, cursor position, OSC colours, OSC 52, XTVERSION, colour scheme,
  XTWINOPS sizes). Keys come out in D36's normal form. The decoder has no clock: `waiting` says it
  holds bytes a timeout would decode, and the driver calls `expire`. `CSI 1 ; m R` is a cursor
  report only when one is expected or its row is not 1. What it cannot read is `Unknown` with its
  bytes. Tests per encoding, and a property that bytes decoded in pieces give the events decoded
  whole. `Tendril.Keymap.Key` gains Begin, the lock keys, Print Screen, Pause, the menu key,
  `Media` and `Modifier` keys, which the kitty protocol reports, and `describe` names them.
- Fixed in review of M2.7, each with a numbered regression case:
  - `ESC ]`, `ESC P`, `ESC X`, `ESC _` and `ESC ^` always began a string sequence, so M-] then C-g
    was an empty OSC, `Unknown`, and both keys were lost; until the timeout, all typed after M-]
    was held. A body that is empty or holds a C0 control is now alt on the character after ESC at
    once, since no reply has one (regression 32).
  - The length bounds were checked only while a sequence was incomplete, so a long sequence decoded
    whole and in pieces gave different events, and SS3 had no bound. A CSI or SS3 past 4096 bytes,
    or a string sequence past 16 MiB, is now not one, complete or not (regression 33).
  - An SGR mouse report with button code 15 (bits 6 and 7 over a low 3) was a press of no button.
    Only a plain 3 is no button; the rest are `Unknown` (regression 34).
  - An unfinished string sequence was copied and rescanned from its start on each read, so an
    OSC 52 reply of megabytes in 4 KiB reads took quadratic time. It is held in pieces and each
    read is scanned once, as a paste is (regression 35).
  - An SS3 sequence whose final byte names no key was `Unknown`, so M-O then `a` typed quickly lost
    both keys. It is now not SS3: alt on `O`, and the rest after it (regression 36).
  - A DSR 6 the terminal never answered left a cursor report due for good, so every later
    Ctrl+F3 (`CSI 1;5R`) was a cursor position. DA1's reply, the sentinel after the queries, now
    ends every report due (regression 37).
  - With Caps Lock and shift, kitty's shifted alternate key (the capital) was taken first, so the
    chord was `A` where the key typed `a`. Caps Lock is now applied first (regression 38).
  - xterm's `CSI u` (formatOtherKeys) sends the character shift typed, but shift was kept on a
    character without case, so Shift+1 as `CSI 33;2u` was `S-!` and typed nothing. With shift
    alone and no shifted key or text, the code is now the character typed (regression 39).
- Also changed in that review: `csi` and `stringSequence` use `unsnoc` and `indexMaybe`, not the
  partial `last` and `index`, and one `safeToEnum` serves the kitty keys and mode reports.
- The decoder's roundtrip (M2.8, DESIGN.md §11.2): `Test.Tendril.Term.Roundtrip` generates a key
  event as a platform reports it (a US key, its modifiers and locks, press, repeat or release)
  under random key-encoder options (legacy, cursor and keypad application modes, mode 1036,
  modifyOtherKeys, DECBKM, any kitty flags), has libghostty-vt encode it, and decodes the bytes
  alone. They must give the event the mode can carry, in D36's normal form, as the test's model of
  each encoding says; where the model says a mode cannot carry it, the reason is tabulated and the
  bytes must decode to one key at most and nothing `Unknown`. The same for SGR and SGR-pixel
  mouse reports under each tracking mode. The model was first checked against every key, modifier
  set, lock state, action and mode, 2.6 million combinations, and the property runs 100,000 keys
  and 10,000 mouse reports in about 1.3 seconds. libghostty-vt 1.0 encodes no media key, no
  context-menu key under kitty and no mouse button past 9 (§14.2).
- Fixed, found by the roundtrip, each with a numbered regression case:
  - Regression 39's reading of xterm's `CSI u` (shift alone, no shifted key or text: the code is
    the character typed) also took kitty's releases and repeats, and the keypad's functional
    codes, so a Shift+Space release was a Space release and Shift+keypad 0 was `0`. It now needs
    a character's own code and no event type, which xterm's has; anything else is kitty's and
    keeps shift (regression 40).
  - Kitty reports the keypad's 5 as its functional code with base layout key `5`, which the
    decoder reads as the key `5` itself, so the event's `base` repeated its key. A base layout
    key that is the key is now dropped (regression 41).
- Fixed in review of M2.7's decoder, with a numbered regression case:
  - ESC ESC was alt on a following CSI or SS3 key, or Escape before any other CSI, but before an
    OSC or DCS it was M-ESC, so a colour or XTVERSION reply that arrived just after Escape had its
    bytes typed as keys. A string sequence after ESC is now read as one, and the first ESC is
    Escape (regression 42).
  - A string sequence after ESC ESC that had not ended was held as bytes, not in pieces, so each
    read copied and rescanned it, as regression 35 was: a large reply just after Escape took
    quadratic time. It is now held as a string sequence after an Escape (regression 43).
- Also changed in that review: the decoder builds alt and shift chords with `Tendril.Keymap`'s
  `withAlt` and `withShift`, and SS3 reads its modifier with the CSI parameters' `decimal`.
- T4's layout and its screen goldens (M2.9, DESIGN.md §5.6, §11.2, D38): `Tendril.Render.Style`
  (colours as the host's default, a palette entry or RGB; the SGR attributes; an OSC 8 link),
  `.Doc` (lines of styled runs with a cursor mark, and boxes anchored below the cursor or at a
  cell), `.Grid` (abstract rows of cells, made only by `grid`, which blanks whatever the host would
  draw otherwise) and `.Layout` (wrapping as a terminal does, tabs, controls drawn as `^X` and
  never sent, boxes moved left to fit). `Tendril.Term.Output`'s `paint` draws a grid whole; the
  diff and synchronized output are M2.10's. `Tendril.Text.Width` gains `pieces` and `peakWidth`.
- `tendril-test` paints documents on a headless libghostty-vt terminal: ten goldens of the screen,
  each row's cells, the styled runs and the cursor (prompt, output above the region, every style,
  wrapping, clusters with and without mode 2027, controls, a menu, no cursor, an empty document),
  and a property that a generated document, laid out at any width in either mode and painted,
  reads back as its grid cell for cell, with its cursor (10,000 cases a run; 600,000 passed).
- The property found that libghostty-vt 1.0's `print` is not its segmenter (§14.2), confirmed in
  its source; the layout and `grid` now model each rule: a code point below U+0100 never joins the
  cell before; a cluster's leading zero-width code points are dropped; one column wide nothing
  joins; a cluster wide until a VS15 makes it narrow wraps from the last column; a stray variation
  selector is in no cell (without mode 2027, any not after a pictograph that is not a modifier
  base); and a glyph joins the cell before it, a blank's space included, when the two segment as
  one.
- Fixed in review of M2.9, each with a numbered regression case:
  - `paint` reset the host's SGR but not its OSC 8 link, so a link the output above the region
    left open made the painted cells links too. It now ends any link first (regression 44).
  - `grid` let a wide glyph's tail keep a style of its own, but the host draws the tail in its
    head's style. The tail now takes it (regression 45).
  - A box with no lines still grew the grid down to its anchor row, so `paint` drew blank rows.
    It now adds none (regression 46).
  - `osc8` sent a URI's non-ASCII code points as raw UTF-8, but OSC 8 carries only bytes 32 to
    126. Everything from DEL up is now percent-encoded (regression 47).
  - A box anchored at a row far past the grid's last allocated a blank row for each row before
    it, without bound. Such a box now starts on the row below the last (regression 48).
  - `grid` held a link's URI as given, but the host keeps it as OSC 8 carries it, percent-encoded,
    so a cell linked outside ASCII was not what the host showed. `grid` now holds
    `Style.linkUri`'s form, which `paint` sends, and the property generates such links
    (regression 49).
- Also changed in that review: `peakWidth` measures a cluster in one pass with `clusterWidth`,
  not once for each prefix, which was quadratic in the cluster's length. The property also checks
  that the host's row below the grid stays blank.
- The diff and frames (M2.10, DESIGN.md §5.6, §11.2): `Tendril.Render.Diff` (`scroll`, the
  window of a grid taller than the screen, kept until the cursor would leave it; `changes`, each
  changed row's cells, with trailing blanks erased) and `Tendril.Term.Output`'s `Region` and
  `frame`, which draw a grid's window over the last by relative cursor moves, `EL` and `ED`, in
  synchronized output (2026) or with the cursor hidden, and send nothing when nothing changed.
  `Grid.window` cuts a grid's rows. `tendril-test` gains `Test.Tendril.Render.Diff`: frame cases,
  three goldens (a menu closing below output; a window following the cursor through ten lines on
  a four-row screen; a menu opening below a prompt on the screen's last row), and the property
  that grids drawn one after another, each like the one before and some taller than the screen,
  leave the host as painting the last window whole does, cells, cursor and scrollback (10,000
  cases a run; 200,000 passed).
- Found by that property, each with a numbered regression case:
  - A wide glyph whose text changed while its tail stayed equal was drawn without the tail in its
    span, so the frame miscounted the cursor's column and moved it one cell too far
    (regression 50).
  - libghostty-vt's `print` places a cluster that is wide until a VS15 makes it narrow in two
    cells and then blanks the second in the cluster's style and link (§14.2). `paint` always
    covered that cell; a span that ended on the cluster left it styled. Such a span now takes
    the cell after it (regression 51).
  - Found in review: that cell, when it was a wide glyph's head, was drawn without its tail, so
    the frame miscounted the cursor's column. The cell taken is now checked as the span's end in
    turn (regression 52).
  - Found by the frame benchmark: a completion menu below a prompt on the screen's last row was
    outside the window, which held only the cursor's row. A grid now has a `reach`, the rows of a
    box below the cursor, which `scroll` keeps in the window with the cursor's row, as many as fit
    (regression 53, DESIGN.md §5.6).
- `tendril-bench` gains a `Render` group, `frame` on a 160×50 screen (DESIGN.md §12.3).
- The editor core (M2.11, DESIGN.md §5.5, §5.8, D39, D40): `Tendril.Editor`'s `step`, one pure
  function from an input (a host event or an answer) and the editor's state to its next state and
  its requests, with `Plugins` and their defaults (no highlighting, every input complete, brackets
  for structural selection). An answer for any revision but the current one is dropped; after
  `NotReady`, host input and the answers that change the text are held and replayed in order when
  `Validated` arrives. A `Revision` pairs the edit state's version with a count of undo trees, so
  recalling history and returning to the input never reuse one. History is browsed by paged
  queries; C-c interrupts, C-d ends an empty input, and up and down past the first and last lines
  recall history. `Command` gains `DeleteOrEndInput` (C-d in the Emacs keymap), `QuotedInsert` and
  `AskRegister`, which read the next key (bound to C-q, C-x r s and C-x r i), and `ReplaceAll`, for
  the external editor's answer; `Tendril.Edit.Command` gains `setSelection`,
  `Tendril.Edit.Undo` `reselect`, and `Tendril.Keymap` `controlChar`, `chord`'s inverse on the
  control characters, which C-q inserts, and `Tendril.Edit.Motion` `onFirstLine` and `onLastLine`,
  where `LineUp` and `LineDown` stay and the editor recalls history instead. `tendril-test` gains `Test.Tendril.Editor`: unit cases with no
  thread, and properties over random sessions that revisions only grow, that one revision is one
  text, and that a stale hint is dropped.
- T3's widgets and the renderer (M2.12, DESIGN.md §5.5, §5.8, D41): `Tendril.Widget.Prompt`,
  `.Menu`, `.Hint`, `.Popup` and `.Search`, and `Tendril.Editor.View`'s `view`, a pure function
  from the editor's state to the live region's `Doc` (the input after its prompt in the
  highlighter's styles, the selection and the diagnostic's range over them, the hint, the
  diagnostic's message or the search's line, and the completion menu as a popup a page of eight at
  a time). `Command` gains `OpenMenu`, `HistorySearch` and `ReplaceRange`, bound in the Emacs
  keymap to Tab, C-r and C-s. While the menu or a search is open the editor reads a key by the
  command it is bound to, so the widgets follow the keymap. A history search sends its text to the
  history (`HistoryQuery` gains `matching`) and leaves the input alone until a match is taken; a
  motion forward from the end of the input takes the hint, all of it or a word.
  `CompletionList`, `Candidate` and `Hint` move to the widgets, and `Tendril.Editor` re-exports
  them; `Tendril.Render.Layout` gains `measure`. `tendril-test` gains `Test.Tendril.Widget`, with
  eight screen goldens, each read before it was accepted: the prompt and its continuation, the
  hint, the menu and its second page, a diagnostic under a selection, and a search found and
  failing.
- `tendril-bench`'s `Render` group gains `menu box 8` and `menu box 2,000`: the menu's box alone,
  for a short list and one a language server might give (DESIGN.md §12.3). The first figures put
  2,000 candidates at 11.6 ms and 44 MB a frame, every candidate measured for the columns on each
  one, so a `Menu` now keeps its columns' widths, lazily, one pair for each width mode: 76 µs and
  370 KB a frame. The baseline gains the two rows.
- Fixed in review of M2.12, each with a numbered regression case:
  - After Tab, only an edit cancelled a menu still waiting for its completions, so a motion or
    C-g before they came did not stop the menu opening, or a lone candidate going in. Any command
    but `OpenMenu` now cancels it (regression 54).
  - Completions were kept by revision alone, and a motion keeps the revision, so Tab elsewhere in
    the line opened the menu on the old completions and a choice replaced their old range. They
    are used, and a waiting menu opens, only when the cursor is in or at an end of that range;
    otherwise Tab asks again (regression 55).
  - `Tendril.Widget.Search`'s `showing` guards an empty search text before `T.breakOn`, which is
    partial. Unreachable before, so no regression case.
  - Taking a search's match left browsing, so the input typed before the search was gone: undo
    stopped at the match, and Down did not bring it back. The match is now browsed as a recalled
    entry is: moving on past it puts the input back, and moving back recalls the newest entry
    (regression 56, DESIGN.md D41, D-deferred-15).
  - A hint was drawn only with the cursor at the end of the input, so it vanished when the cursor
    moved left, and `WantHint` called it a hint for the text at the cursor. As fish's suggestion
    is for the command line, a hint is now for the whole text: drawn after the input's end
    wherever the cursor is, kept until the text changes, and taken only by a motion forward from
    the end (regression 57, §5.8). A screen golden, `hint-cursor-back`, read before it was
    accepted, shows the hint after the input with the cursor moved back into it. `WantHint`
    no longer sends the cursor, since a hint asked for mid-input was the one taken at the end.
  - With a tab in the primary prompt, the default continuation's blanks were too narrow, since
    `measure` counts no tab and the layout draws one to its stop. `promptLines` turns a prompt's
    tabs into blanks to their stops (regression 58).
  - Regression 54's fix reached only some of `command`'s branches: the history keys (Up on the
    first line, M-p, M-n) and a structural expansion that found nothing were handed the state
    from before it, so Tab then Up still opened the menu when the completions came. `command`
    now forgets the waiting menu, and the replaced selections, once before it dispatches, and
    every branch starts from that state (regression 59).
  - A search's text deleted while its query was out (C-r, a, Backspace), then typed again after
    the answer came, sent no query, since the answer was dropped but the query kept, so the
    search waited for ever. An answer for a text the search no longer has now ends its query
    (regression 60).
  - Up with its page still to come, then C-r, let the history's answer change the input under
    the search. Starting a search drops a history move still owed (regression 61).
  - Completions whose range was not the cursor's left the menu waiting, and Tab then neither
    opened nor asked again. Such an answer now gives the waiting menu up (regression 62).
  - The external editor's text, come while a history search was open (C-x C-e, then C-r),
    replaced the input under the search, and taking a match then threw it away. It now ends the
    search, as C-g does, and then replaces the input (regression 63, §5.8, D41).
  - `tendril/CLAUDE.md`: the renderer is exempt from the rule against `toText` of the whole
    buffer on a keystroke's path, since it draws the whole input.
- CI built libghostty-vt for its runner's CPU and cached it, so a runner with an older CPU that
  restored the cache killed `ghostty-vt-ffi-test`, `ghostty-effectful-test` and
  `ghostty-effectful-bench` partway through, with no message. CI now builds and caches the
  baseline-CPU build (`build-libghostty.sh --release`, D17, §2.8). No regression case: the fault
  was the workflow's, and a test cannot pick the runner's CPU.
- Fixed in review of M2.12's widgets (PR #47), each with a numbered regression case:
  - A prefix key (C-x) after Tab did not give up the menu waiting for its completions, so they
    opened it, or put a lone candidate in, part way through the key sequence, and leaving that
    menu left the prefix pending. A prefix now gives the waiting menu up, as a command does
    (regression 64).
  - A history search showed "failing" while a move waited for the next page of matches, after a
    move that had failed. A move that waits clears the failure (regression 65).
  - A primary prompt with a line feed in it gave the default continuation blanks as wide as all
    its lines together, and measured a tab after the line feed from the wrong column. The blanks
    are as wide as its last line, and a line feed starts the column again (regression 66).
  - A history search started again from the newest entry on every key typed, so Enter pressed
    before the history answered took nothing, and the match shown flickered to the input. A new
    text now keeps the match shown while it contains the text, and moves made meanwhile go on from
    it (regression 67); with no match shown, a key that would take one waits for the answer, with
    the input after it (regression 68, §5.8, D44).

- T5's terminal I/O (M2.13, DESIGN.md §5.7, D42): `Tendril.Term.Caps`, pure, gives the startup
  queries (the kitty keyboard flags, DECRQM for 2026, 2027 and 2004, then DA1 as the sentinel),
  folds the replies, and derives `sync`, `widthMode` and the modes to turn on and off: the kitty
  protocol pushed with flags 5 and popped, 2027 where settable, bracketed paste, and none a host
  had set already. `Tendril.Term.Tty` enters raw mode under `bracket`, puts the terminal back and
  the modes off around a stop (`SIGTSTP`, and `suspend`) and on `SIGHUP`, `SIGTERM` and `SIGQUIT`,
  and back on with a redraw on `SIGCONT`; it reads the size through a C function returning
  `TIOCGWINSZ` packed in an integer, runs an action on `SIGWINCH`, reads with a timeout and probes
  the host, keeping keys typed ahead. tendril depends on `unix`. `tendril-test` gains
  `Test.Tendril.Term.Caps` and `Test.Tendril.Term.Tty`, which plays the host on a pseudo-terminal
  and stops and kills a forked child to check the terminal is put back.
- A resize (M2.13, DESIGN.md §5.6, D43): `Tendril.Term.Output`'s `resized` returns the cursor to
  the live region's first row after the host rewraps the region's rows (`Rewraps`) or cuts them
  (`Truncates`), erases below it, and starts from a region with nothing drawn, so the next frame
  draws whole at the new width. A host's reflow counts a written space, so a frame's `EL` now
  starts where a row's trailing plain blanks start, never later, and the host holds each row up to
  them, as the grid has it. `Tendril.Term.Caps` asks for in-band resize reports (2048) and turns them on where the
  host can (`inBandResize`). `Test.Tendril.Render.Diff` gains a property, against libghostty-vt's
  reflow at any pair of widths: after output, a few frames, a resize, `resized` and a frame, the
  host shows what it shows given only the output, the resize and the frame.
- Fixed in review of M2.13's terminal I/O (PR #48), each with a numbered regression case:
  - A stop to an orphaned process group (canopy started straight from a terminal, with no shell's
    job control) is discarded and no `SIGCONT` follows, so the editor went on in a cooked terminal
    with its modes off. `stop` now enters raw mode again, sends the modes on and redraws when it
    comes back still stopped (regression 69, §5.7, D42).
  - A stop or fatal signal ignored before `withRaw` (`nohup`'s `SIGHUP`) was caught, and then
    stopped or killed the program. It now stays ignored; `SIGCONT` is always caught (regression 70).
  - `stop` put its handler back outside the lock, so it could do so after `withRaw` had put back
    the one before. It now does so under the lock (regression 74, which runs the handler once
    `withRaw` has returned).
  - DESIGN.md's D42 and D43 rows gain their sections column, and `frame`'s Haddock points to
    `resized`. The fatal-signal test's child now has a process group of its own.
  - Putting the terminal back did not show the cursor, so after a stop or a fatal signal during a
    frame that hid it the shell had none. `restore` now sends DECTCEM's show (regression 71).
  - A signal's bytes could land inside a frame's, since `send` took no lock. A frame now goes
    through `Raw`'s `write`, which holds the handlers' lock and writes nothing while the program is
    stopped. No regression case: Linux writes one `write()` to a terminal whole, so the
    interleaving needs a frame's write cut short by a signal, which a test cannot arrange
    (§11.1's exception).
  - A fatal signal between raw mode and its handlers left the terminal raw. `withRaw` now installs
    the handlers first, and enters raw mode under the lock unless a handler has put the terminal
    back. No regression case: the window is a few instructions wide (§11.1's exception).
  - `probe` took a `Tty` and wrote its queries with `send`, outside the lock. It now takes the
    `Raw` and writes them through `write` (regression 75: once raw mode is left it sends
    nothing), and `send` is no longer exported, so every byte written to the terminal goes through
    the lock (D42). DESIGN.md gains D-deferred-16: how `resized`
    learns how far up the region's first row can be, answered by M2.14's cursor position report.
  - `probe` dropped a reply before DA1's that was to none of its queries, so a caller waiting for
    the answer to a query it sent before (a cursor position, DA2) waited for ever. A reply that
    changes nothing in the `Caps` is now kept with the other events (regression 72).
  - `stop` installed `SIGTSTP`'s default action outside the lock, so a stop as the body returned
    could install it after `withRaw` had put the caller's handler back, and every later `SIGTSTP`
    stopped the program unseen by that handler. The default is now installed under the lock, and
    not once raw mode is left (regression 73).
  - A fatal signal while a write blocked (a host reading nothing) waited for the lock the write
    held, and its own write would have blocked too, so `kill` never killed. It now waits at most
    200 ms, then sets the cooked attributes with no lock and nothing written, and kills
    (regression 76). That needs the threaded runtime, on which a handler runs while a write
    blocks: `tendril-demo` and `tendril-test` are now built `-threaded` (§5.7, D42).
  - `receive`'s Haddock says a limit of 0 or less reads nothing, so it is no poll, and that a
    driver expires the decoder only after a positive wait came back `Quiet`.
- CI's allocation gate failed now and then on `ghostty-effectful-bench`'s `Feed.sgr` and
  `Feed.unicode` with no change to what they run: tasty's progress display allocates on its own
  thread while a benchmark runs, and the runtime counts it as the benchmark's. CI now passes
  `--hide-progress` (DESIGN.md §12.3, §2.8). No regression case: the fault was the measurement's,
  and its noise is what a run would have to catch.
- The driver (M2.14, DESIGN.md §5.5, §5.8, D45): `Tendril.Effect` defines `LineEditor`
  (`ReadInput`, `Commit`, `Redraw`), `Completer` and `History`, with a completer from the history's
  words and hints, one that gives nothing, an append-only history file and a history in memory.
  `Tendril.Run`'s `runLineEditor` runs `step` from the terminal: an input thread decodes it with the
  escape timeout, a completer thread asks only the newest request of each kind, and the caller's
  thread steps each burst of events and draws one frame, the screen behind a lock so a commit may
  come from any thread; a resize returns to the region's first row under the `reflow` setting.
  `Tendril.Term.Output` gains `commit`, and `Tendril.Render.Doc` `Surface`. tendril
  depends on `effectful-core`, `effectful-th`, `stm` and `directory`. `tendril-test` gains
  `Test.Tendril.Effect` and `Test.Tendril.Run`, which drives sessions on a pseudo-terminal,
  including a completer that answers late. DESIGN.md's D-deferred-16 is restated: the driver sends
  no cursor position report after a resize.
  - `runHistoryFile` read its file unguarded, so a history file that existed but could not be read
    ended the program before its first input. It is now an empty history (regression 77).
  - A history file `runHistoryFile` made had the umask's mode, usually 0644, so other users could
    read what was typed. It is now made 0600, as a shell's is (regression 78).
  - `Tendril.Effect`'s header said the history is called only on the editor's thread, but
    `runCompleterFromHistory` calls it from the completer's, so a history's state is shared state.
  - `Test.Tendril.Run`'s session waited for its pseudo-terminal reader to say it was done, which
    it said only if it ended normally, so a `receive` that threw hung the suite. The reader now says
    so however it ends, and its exception fails the test. No regression case: the fault was the
    test harness's own, and a case would need a pseudo-terminal whose read fails other than by EIO.
  - A completion asked for stayed wanted after its text changed, and the completer thread, which
    takes completions first, asked it, to have its answer dropped as stale, before the hint for the
    text there now. The editor's thread now drops a request whose revision is no longer current
    after each burst (DESIGN.md §5.8, D45; regression 79).
  - A commit drew at the width the editor's thread had last read, so one from another thread after
    the host narrowed, but before the editor's thread read the resize, erased from where the
    region's first row had been rather than where the host's reflow put it, leaving rows of the old
    input on the screen. Every draw now reads the size under the screen lock and takes a new one
    first (DESIGN.md §5.8, D43, D45; regression 80).
  - A `readInput` an exception ended (a `timeout`) left its input drawn and its state unsaved, so
    a commit printed above an input nobody was reading, and the next read started empty, without
    the keys the first had taken. It now erases its region and puts back the editor's state and the
    events it had not stepped (DESIGN.md §5.8; regression 81).
- `tendril-demo` (M2.15, DESIGN.md §5.1): a readline over `runLineEditor` with the Emacs keymap,
  the history in `$XDG_STATE_HOME/tendril/history` (`--history FILE`, `--no-history`), word
  completion and hints from it, each input printed back above the next, and `--tick SECONDS`, a
  timer that commits a line from another thread while an input is edited. Its validator goes on to
  a new line while a bracket is open or the last line ends in a backslash, indented two columns a
  bracket. The executable depends on `directory` (1.3.7 or later, for `XdgState`),
  `effectful-core`, `filepath` and `text`. Its command line and validator are
  `Tendril.Demo`, in `demo-lib/`, which `tendril-test` also builds. M2's exit.
- Fixed in review of M2.15's demo (PR #52), each with a numbered regression case unless it says why not:
  - The validator clamped its bracket count at zero only at the end, so a closing bracket with
    nothing open closed one opened after it, and Enter submitted `) (`. It clamps at every
    character (regression 82).
  - A history directory that could not be made (`--history /root/x/h`) threw before the first
    prompt. `runHistoryFile` now makes its file's directories when it first appends, under the
    guard that keeps what it cannot save in memory, and the demo makes none; the library depends
    on `filepath` (regression 83).
    A home `getXdgDirectory` cannot find leaves the history in memory only, too; no case covers
    that, since it would mean unsetting the test process's `HOME`.
  - A `--tick` whose microseconds overflowed an `Int` was taken, and the timer printed with a
    wrapped delay. It is refused (regression 84).
  - `--help` and `--version` were answered only as the last argument. They are answered wherever
    they come (regression 85).
  - The demo's `directory` bound allowed versions before `XdgState` (1.3.7). No regression case:
    a test cannot pick the solver's version.
  - The demo committed each input's echo after `readInput` returned, when the region was already
    released, so a line from `--tick` could print between the input and its echo. A
    `PromptSpec`'s `afterSubmit` is now drawn with the submitted input, in one draw under the
    screen lock, and the demo echoes through it (DESIGN.md §5.8, D46). `PromptSpec` is a record of
    two fields, and `promptSpec` builds one that prints nothing. Regression 86 shows the echo drawn
    with its input; the window itself, between two draws, is one a test cannot arrange (§11.1).
  - The validator counted brackets in strings and character literals, so Enter on `print("(")`
    went on to a new line. It skips a double-quoted string, which ends at its closing quote or its
    line's end, and a character literal (`'('`, `'\''`), and takes a prime (`f' (x`) as no quote
    (DESIGN.md §5.1; regression 87).
  - `runHistoryFile` made a history file's missing directories with the umask's mode (often
    0755), though its documentation has them its owner's alone, as the file is. They are made 0700
    (DESIGN.md §5.5; regression 88).
  - A prompt's `afterSubmit` that threw lost its input: it was evaluated in the input's draw,
    after the editor had moved past the submit, so the input was erased and the next read started
    empty. It is evaluated whole first, and one that throws ends the read with the input kept
    (DESIGN.md §5.8, D46; regression 89).
  - `tendril-demo` prints nothing after an empty input, where it printed a bare `=> `, and its
    `echo` is in `Tendril.Demo`, where `tendril-test` reaches it (DESIGN.md §5.1). No regression
    case: it was a choice, not a bug, and a test covers `echo`.
  - `tendril-test` built `Tendril.Demo` from `demo/`, which holds the demo's `Main.hs` beside the
    test's, so its `main-is` was the test's only by the order of its source directories.
    `Tendril.Demo` is in `demo-lib/`, which both build. No regression case: a build layout.
- A clarity pass over tendril, with no change in behaviour:
  - `bracketEnclosing`, the default `enclosing` plug-in, moves from `Tendril.Editor` to a T1 module
    of its own, `Tendril.Edit.Bracket` (DESIGN.md §5.2): it is a function of a buffer, like a
    motion, and the editor never calls it.
  - `Tendril.Edit.Register.appendTo` is gone: nothing called it. Vi's upper-case registers (M6.1)
    can add it back with the commands that use it.
  - `Tendril.Run` draws through one helper over the screen's region in place of six copies,
    `Tendril.Term.Input` builds chords with `key`, `Tendril.Editor.View.inputLines` loses an
    unused parameter, and several private names say what they are.
  - `bracketEnclosing`'s two walks, out from the range's start and on from its end, are one
    (`unmatched`), held to what they did by a property against a model that cancels pairs.
  - tendril's layers (DESIGN.md §5.2) are a lint rule, `.hlint.yaml`'s rule 8 (D47); the widgets'
    use of layout, T3 on T4, is the one exception and is stated.
- `defaultTheme`'s hint is grey (the palette's 8) as well as faint: a host that ignores SGR 2, as
  some multiplexers do, drew the hint in the input's own colour. The `hint` and `hint-cursor-back`
  widget goldens hold the colour. No numbered regression case: a style, not a bug in tendril.

### M1: ghostty

- `ghostty-vt-ffi-test` is the full layout test (DESIGN.md §3.4): it parses the linked library's
  `ghostty_type_json()` and checks every bound struct's size, alignment, field names, offsets and
  sizes, and every named enum value, against the binding's `hsc2hs` values. The binding exports those
  values as descriptors (`Ghostty.FFI.Layout`), and binds `ghostty_type_json`. Each struct's `Storable`
  instance is checked against its descriptor (size, alignment, and a poke/peek round trip over
  zeroed and all-ones memory). Each enum's `Unknown` view is built from its descriptor and checked,
  through a total match, to exclude exactly the named values. `scripts/check-layout-rows.py`, in CI,
  fails if a bound type has no descriptor or no row.
- `GhosttyBuildInfo` has the `COMPLETE` set and `GhosttyBuildInfoUnknown` view §3.3 requires, which
  M0 left out.
- `ghostty-vt-ffi` binds `terminal.h` (M1.2): `Ghostty.FFI.Terminal` (lifecycle, every
  `GhosttyTerminalOption` and `GhosttyTerminalData` key with its type documented, VT writes,
  `vt_write_until` and its boundary enums, continuations, the viewport, compression, grid refs) and
  `Ghostty.FFI.Terminal.Callbacks` (every callback type with a `wrapper`, and the structs they
  receive). Also `Ghostty.FFI.GridRef` (untracked and tracked refs), `Point`, `Style`, `Device`,
  `Modes`, `Allocator`, and the parts of `color.h`, `osc.h`, `size_report.h`, `io.h` and `screen.h`
  these need. 59 descriptors, each with a layout-test row, and a behavioural test of the shims,
  callbacks and `vt_write_until`.
- DESIGN.md §3.3, §4.5 and §14.2: five functions take a struct by value, so they call
  `static inline` pointer shims (`include/gvtffi_shims.h`). The `ENQUIRY` and `XTVERSION` callbacks
  return one, so no Haskell function can be them. `terminal_reset`, `_resize`, `_set` and
  `_continuation_write` are `safe` as well as the writes, because each can run a callback, and
  `_compress` is `safe` because a full pass can stall. Tagged unions are sums, and the binding never
  supplies an allocator.
- `ghostty-vt-ffi`'s mechanical code is generated from the pinned headers by
  `scripts/gen-ghostty-ffi.py`, from templates in `ghostty-vt-ffi/gen/`, and CI checks it is current
  (`--check`). Callback types are derived from their C typedefs, and their docs are the header's.
- `scripts/check-ghostty-coverage.py`, in CI, fails on any function or type in the pinned headers
  that is neither bound nor listed in `ghostty-vt-ffi/coverage.txt` with the PLAN.md step that binds
  it, and on an entry that no longer defers anything. 132 symbols are bound and 295 deferred.
- The layout test requires every enum to name every value the library has, so a value a pin bump
  adds fails the test. `build_info.h` is now bound whole for it (`GhosttyBuildInfo`'s other eight
  keys, and `GhosttyOptimizeMode`), and DESIGN.md §2.8, §3.1, §3.3 and §3.4 say so.
- `ghostty-vt-ffi` binds render state and formatting (M1.3's first half, of the two the plan allows):
  `render.h` whole as `Ghostty.FFI.Render` (render state, update phases, every data key and
  option, row, cell and image-placement iterators, dirty iteration, row ids, the sized cursor and
  colour structs); `screen.h` whole as `Ghostty.FFI.Screen` (cell and row keys, the bulk cell view),
  now generated rather than hand-written; `selection.h` whole as `Ghostty.FFI.Selection`
  (selections, word/line/output/all derivation, adjust, order, contains, equal, one-shot formatting,
  and the gesture state machine); `formatter.h` whole as `Ghostty.FFI.Formatter`; and `types.h`'s
  `GhosttyFormatterFormat`, `GhosttyBuffer`, `GhosttyCodepoints` and `GhosttySurfacePosition`.
  105 descriptors, each with a layout-test row, and behavioural tests of each new shim, the dirty
  iteration, and the agreement of every reading path (keyed, raw, bulk, sized struct) and every
  output path (writer, buffer, allocation). 241 symbols bound, 186 deferred.
- DESIGN.md §3.3 and §14.2: at the pin, 18 functions take a struct by value and one returns one, so
  `include/gvtffi_shims.h` is now generated by `scripts/gen-ghostty-ffi.py` (`{{shim F}}`), M1.2's
  five shims with it; eleven are bound. `io.h`'s `GhosttyMimeReaderFn` receives structs by value,
  so like `ENQUIRY` and `XTVERSION` it can only be written in C. The formatter's and selection's
  format calls are `safe` although they run no callback, because they walk the scrollback.
- DESIGN.md §3.3, §5A.2 and §14.2: `capi` checks less than §3.3 said. A probe (GHC 9.12.4, GCC 16)
  showed that an integer of the wrong width or signedness converts silently and truncates, and that a
  `Ptr` to a Haskell type, so every struct pointer and every handle, reaches C as `void *` and is
  accepted for any pointer. `scripts/check-ghostty-signatures.py`, in CI, now compares each of the 94
  `capi` imports, the 22 callback types and the 48 struct records with the headers' C types by name.
  Mutating a width, a handle, a result, a pointee, a field, an array, a union arm, a synonym or a
  callback parameter each fails it. `tree-sitter-ffi` gets the same check at M4.1.
- `scripts/check-ghostty-safety.py`, in CI, ties each `safe`/`unsafe` decision to a fingerprint of
  the function's header doc and prototype (`ghostty-vt-ffi/safety.txt`), so a pin bump that changes
  what a bound function documents fails until it is re-read and recorded with `--update`. The 94
  decisions were recorded as they stand; no header doc of an `unsafe` call mentions a callback.
- `ghostty-vt-ffi` binds encoders, parsers and unicode (M1.3's second half), completing M1.3:
  `key/event.h` and `key/encoder.h` (`Ghostty.FFI.Key.Event`, `.Key.Encoder`: key events,
  `GhosttyMods`, every `GhosttyKey`, the encoder and its options, `GhosttyKittyKeyFlags`);
  `mouse.h`, `mouse/event.h` and `mouse/encoder.h` (`Ghostty.FFI.Mouse`, `.Mouse.Event`,
  `.Mouse.Encoder`, with `GhosttyMouseShape`); `focus.h`, `paste.h` (including
  `ghostty_terminal_paste`), `color_scheme.h`, `sgr.h` (the SGR parser, `GhosttySgrAttribute` as a
  sum, `GhosttySgrUnderline`) and `unicode.h` whole; and the rest of `color.h` (parsing, palettes,
  the X11 table, luminance), `osc.h` (the OSC parser), `modes.h` (DECRPM), `size_report.h` (the
  encoder) and `io.h` (readers and the MIME reader). `GhosttyKittyGraphics` is bound as a handle
  (`Ghostty.FFI.KittyGraphics`); the rest of `kitty_graphics.h` stays with M6.15. 357 symbols
  bound, 70 deferred, all to M6 or never. 133 descriptors, each with a layout-test row, and
  behavioural tests of every encoder against the sequence it is specified to produce, the six new
  shims, both parsers, the width tables, the colour calls, and a paste into a terminal through a C
  MIME reader (`test/cbits/gvtffi_test.c`) and a Haskell `WRITE_PTY` callback (403 tests).
- DESIGN.md §3.3: seventeen of the nineteen by-value functions now have shims. `ghostty_terminal_paste`
  is `safe` (it runs the MIME reader and `WRITE_PTY`); every other new call is `unsafe`, including
  `paste_is_safe` and `paste_encode`, one pass over a caller's buffer. `gen-ghostty-ffi.py` gains
  `{{defines}}`, for constants a header spells as `#define`s over a scalar typedef (`GhosttyMods`,
  `GhosttyKittyKeyFlags`, the named palette colours), `float`, and callback types that receive a
  struct by value (no `wrapper`). A value pattern that would be its enum's `Unknown` view
  (`GHOSTTY_MOUSE_BUTTON_UNKNOWN`) takes a `Value` suffix. 169 imports, 24 callback types and 56
  struct records pass the signature check, and 169 `safe`/`unsafe` decisions are recorded.

- `ghostty-effectful` has the `Ghostty` effect and scoped terminals (M1.4). `Ghostty` is statically
  dispatched; its operations are plain functions in their modules. `runGhostty` refuses to run
  against any library but the pinned build, returning `Left VersionMismatch`, and every operation
  throws `WrongThread` unless it runs on the thread that ran `runGhostty`.
  `Ghostty.Effectful.Terminal` has `withTerminal` (a rank-2 region, freed by `bracket` on every
  path), `resize`, `reset` and `openTerminals`; a grid extent is never zero (`Extent`).
  `Ghostty.Effectful.Error` has the thrown `GhosttyError` (`OutOfMemory`, `WrongThread`,
  `Invariant` with a closed `ResultCode`). Tests: a mismatch runs nothing, a terminal is freed on
  return, when nested and when its scope throws, and use from a forked thread throws.
- `gen-ghostty-ffi.py`'s `{{pin}}` writes `GHOSTTY_COMMIT` into `Ghostty.FFI.BuildInfo` as
  `ghosttyPinnedCommit`, which the version check compares with the linked library's build metadata.
- DESIGN.md §2.7, §3.4, §4.2, §4.6 and §4.7: `Ghostty` stays static, with one interpreter, since
  libghostty-vt is its own test double; a dynamic `makeEffect` version was tried and dropped, as it
  would put every operation's constructor in one GADT. `GhosttyError` gains `WrongThread`
  and drops `BufferTooSmall` (it never escapes), and `Rejected` and `LimitExceeded` arrive with
  the calls that return them.
- `ghostty-effectful` has typed keys (M1.5). `TerminalData a` and `TerminalOption a`
  (`Ghostty.Effectful.Terminal.Keys`) have a constructor per header row, read with `getT` and
  written with `setT`. A read the header says may have no value is a `Maybe`, and an option takes a
  `Maybe` where the header's null means unset or default. The values are plain types:
  `Ghostty.Effectful.Color` (`Rgb`, a total `Palette`), `.Style`, `.Point` (`Point c`, the coordinate
  system in the type), and `.Mode`, whose `ModeKey r` is indexed by whether the library accepts a
  reset default for the mode, so `SetModeDefault` cannot take one it refuses. `TerminfoName` and
  `ChecksumExtension` make the other two refusable writes unrepresentable. The callback options,
  `SELECTION` and `KITTY_GRAPHICS` are left to M1.6, M6.5 and M6.15.
  A constructor is named for its header row, and a test checks that its marshalling sends that
  row's number.
- Tracked grid references (`TrackedRef s`: `track`, `refPoint`, `moveRef`, `refAlive`, `untrack`,
  `openTrackedRefs`) are owned by their terminal's region and freed with it. `untrack` is
  idempotent, and an untracked reference is never passed to the library again.
- Tests: every data key on a fresh terminal against its expected value; every option written and
  read back where a key reads it; the constructors plus the deferred rows equal the header's enums;
  the mode list equals the modes the library answers for, out of all 2¹⁶ mode numbers, and each
  mode's index matches what the library accepts; references follow their cell into the scrollback,
  refuse points outside the grid, and are freed by `untrack` or with their terminal.
- DESIGN.md §3.3, §4.4, §4.7 and §4.8: the high level closes C enums without an unknown case, and a
  value outside the set throws the new `GhosttyError` constructor `UnknownEnum`. The version check
  and the layout test together rule that value out. §4.4 gains the option rules, the mode index,
  the deferred rows and tracked references.

- `ghostty-effectful` has events and `feed` (M1.6, DESIGN.md §4.5). The binding installs every
  terminal callback but `CLIPBOARD_READ`; each only appends to the terminal's buffer, and is guarded
  so that no exception reaches C (one is thrown after the write instead). `feed` writes with
  `vt_write_until` stopping after each OSC, and between stops reads the cursor for each OSC 133 mark
  and the new title or working directory. `TerminalEvent` and its values are
  `Ghostty.Effectful.Event`. `resize` and `reset` now return the events they cause (the end of a
  render hold, mode 2048's size report).
- `TerminalConfig` answers the program's queries: colour scheme, device attributes, ENQ, XTVERSION
  and size, and whether clipboard writes are accepted. Each is a `TerminalOption` named for its
  callback's row (`SetColorScheme`, `SetDeviceAttributes`, `SetEnquiry`, `SetXtversion`, `SetSize`,
  `SetClipboardWrite`). ENQ and XTVERSION are answered in C (`cbits/gveff_answers.c`), because their
  callbacks return a struct by value. The grid types moved to `Ghostty.Effectful.Internal.Size`.
- Tests: the events of a mixed OSC 133 / bell / title stream, in order, and the same with the
  stream split at every byte; a mark ended by `ESC \` reads the cursor right after it; query
  replies arrive as `WritePty` and follow each answer option; clipboard, notification, progress,
  program status, render hold, reset, resize-request and unsupported-sequence events.
- Fixed in review, each with a numbered regression case: a failure resolving one OSC stop's events
  stopped `feed` there, so the rest of the input never reached the terminal (regression 1; every
  byte is now written, and the failure thrown after); replies were joined only within one stop, so
  an OSC between two replies split them into two writes (regression 2); `setT` causing no event is
  now held by a test rather than assumed (regression 3); the clipboard-write callback read its
  request without checking the struct's `size` (regression 4; a short one is `ShortStruct`, a new
  `GhosttyError`, and the write is denied). A refused `resize` now restores the size its queries
  report. The calls that resolve events moved to `Ghostty.Effectful.Internal.Feed`, which reads the
  terminal's keys directly instead of taking a reader from every caller.

- `ghostty-effectful` has render states and frames (M1.7, DESIGN.md §4.3), in
  `Ghostty.Effectful.Render`. `withRenderState` scopes a render state to a rank-2 region inside its
  terminal's; `withFrame` updates it and scopes a frame (tag `f`), whose `dirtyRows`/`allRows` and
  their `cells` are borrowed until the next update. Cells are copied into `Cell`
  (`Ghostty.Effectful.Cell`: text, width, style, resolved colours, hyperlink, protection, OSC 133
  content). A frame that returns consumes its changes (`ghostty_render_state_clean`); one that throws
  leaves them for the next. Frame and row data are typed keys (`FrameData`, `RowData` in
  `Ghostty.Effectful.Render.Keys`), each held against the header with its deferred rows, as M1.5's
  are; the cell keys a copy reads are held the same way.
- A synchronized-output hold (mode 2026) shows the frame from when it began: the `RENDER_HOLD`
  callback is now C (`cbits/gveff_terminal.c`, renamed from `gveff_answers.c` with the terminal's
  `USERDATA` now a struct), which updates every render state attached to the terminal, as the header
  asks, before calling the Haskell callback that appends the event. A hold the caller ends by
  turning the mode off with `setT` ends at once. A hold that begins while a frame of a render
  state is open does not capture into it, since that would invalidate the rows being read.
- A hyperlink's URI is read from the terminal, so a cell has it only while the terminal is still the
  frame's moment: not in a held frame, nor after the terminal was written to, which a new count of
  changes on each terminal tells.
- Tests: only the rows changed since the last frame are dirty; copied cells survive the next update;
  rows read in any order; styles, palette colours, wide and combining characters, links,
  background-only cells, semantic content; every hold case above; every frame and row key on a fresh
  frame and against the header; row identity through a scroll; the cursor outside the viewport.
- Fixed in review: a hold ended by `setT` turning mode 2026 off was dropped only at the next frame,
  so turning it on again first brought the old hold's frame back (regression 5; `setT` now drops
  the captures itself, and `withFrame` no longer reads the mode). `withFrame` opens and arms its
  frame under `mask`, so an asynchronous exception cannot leave it open for good; a render state
  with no rows has no rows, not 65536; a row move that fails no longer leaves a stale count for the
  next read. `setOption` counts every write itself, and a render state keeps its `Terminal`.
- `Ghostty.Effectful.Format` (M1.8): `format` renders a terminal's active screen, scrollback
  included, as plain text, VT or HTML, and `formatRange` a range of it (`Span`, `Block` or
  `WholeRows`, in any coordinate system; `Nothing` when an end is outside it). Options: unwrap,
  trim, and the terminal and screen extras VT output can carry. A formatter is made and freed inside
  each call, so a range's untracked grid references cannot go stale (DESIGN.md §4.2).
- Formatter goldens (`ghostty-effectful/test/golden/format/`) over canned streams: colours (16, 256,
  direct, attributes), wide and combining characters and a ZWJ sequence, soft wraps (and `unwrap`),
  OSC 8 links ended by ST and BEL, and scrollback; each in plain, VT and HTML, plus a row range, a
  block, a span, and VT without trimming.
- Fixed: a scrollback point past the end of the scrollback resolved to an active-area row, since
  the library bounds a history row only by the whole screen; `track`, `moveRef` and `formatRange`
  now refuse it (regression 6; DESIGN.md §4.4).
- Fixed: `refPoint @'History` of a reference to an active-area cell gave a scrollback row past the
  scrollback (the cell's screen row), the converse of regression 6; it is now `Nothing`
  (regression 7; DESIGN.md §4.4).
- `Ghostty.Effectful.Encode` (M1.9): key and mouse encoders as scoped handles (`withKeyEncoder`,
  `withMouseEncoder`), configured by `KeyOptions`/`MouseOptions` or from a terminal's modes
  (`keyOptionsFrom`, `mouseOptionsFrom`); focus, size, mode (DECRPM) and colour-scheme reports;
  `paste` into a terminal, which returns `Either Rejected [TerminalEvent]` (DESIGN.md §4.7), through
  a C MIME reader (`cbits/gveff_paste.c`); and the terminal-free `isPasteSafe` and `encodePaste`.
  The events encoders take are plain values in `Ghostty.Effectful.Input`: `Key` (every
  `GhosttyKey`, held against the header), `Mods` (a side only with its modifier), `KeyEvent`,
  `MouseEvent`. A cell of zero pixels, which the library ignores, cannot be given (`Extent`).
- `Ghostty.Effectful.Parse` (M1.9): `parseSgr` (parameters and their separators to
  `SgrAttribute`s) and `parseOsc` (a sequence's body to its `OscCommand`, with unimplemented
  numbers kept to a limit), each on a parser made and freed in the call. `Ghostty.Effectful.Unicode`:
  `codepointWidth` and `graphemes` (clusters and their widths, as with mode 2027).
- Found while testing: ghostty's Kitty encoder finds a text key by its unshifted character, so a
  `KeyEvent` without one sends its press as text and no release at all. Documented on
  `KeyEvent.unshifted` and in DESIGN.md §11.2, for M2.8's roundtrip generator.
- `ghostty-effectful-bench` (M1.10, DESIGN.md §12.3): `feed` throughput over about 1 MiB each of
  plain ASCII, SGR-coloured words, wide and combining text, and a REPL transcript of OSC 133 blocks,
  plus plain text in 4 KiB writes and a terminal opened and closed with nothing fed. CI step 8
  (§2.8) gates its allocation against `ghostty-effectful/bench/baseline/ghc-9.12.4.csv` with
  `scripts/check-allocation.py` (cassini's, 10% and a 4 KiB slack); time is reported. First
  figures: plain text at about 700 MB/s; the OSC 133 transcript at about 3.2 µs and 2.9 KB per
  stop, linear in the stops.
- libghostty-vt is pinned at its first stable release, **1.0.0** (M1.11), from commit `c7f68a7f`,
  118 commits behind it. 1.0 freezes the C ABI for 1.x (additions only, a SONAME of
  `libghostty-vt.so.1`, versioned symbols), so this should be the last migration of its size; it
  broke the C API in many small ways to get there. The pin is now a version,
  `ghostty-vt-ffi/LIBGHOSTTY_VT_VERSION` (DESIGN.md D14), built offline from the release tarball and
  its deps tarball, whose sha256 sums the build script pins (checked against upstream's minisign
  key). `scripts/prefetch-zig-deps.py`, the git checkout and the `-Dlib-version-string` stamp are
  gone. `build-libghostty.sh --release` builds for the baseline CPU, for statically linked releases
  (D17). `pkgconfig-depends` is `==1.0.0` (D15).
- The version check (DESIGN.md §3.4) compares the linked `ghostty_version()`, the headers'
  `GHOSTTY_VT_VERSION` and every optional `FEATURE_*` with the pin. `buildMetadata` reports the
  linked version (`1.0.0`), followed by any feature it lacks. `VersionMismatch` keeps its shape,
  with versions.
- The binding follows 1.0: every key enum's `INVALID = 0`; setters returning `GhosttyResult`; the
  encoders' `setopt` renamed `set`; one `uint8_t` buffer shape; `GhosttyGridRef`,
  `GhosttySelection`, `GhosttyStyle` and every callback payload frozen (no `size`; `GhosttyStyle` is
  16 bytes, its attributes and underline in a `GhosttyStyleFlags` word); the formatter's keyed
  options (`ghostty_formatter_set`/`_get`, `GhosttyFormatterOption`, `GhosttyFormatterExtras`) in
  place of its options structs; the selection-format functions removed (a selection is formatted
  through the formatter); `GhosttyCursorStyle` and `GhosttyImageLayer` merged into `types.h`;
  `ghostty_version` and `GhosttyCodepointBuffer` bound. Six shims went and two came (13 bound).
  Every bound function's rewritten doc was re-read for `safe`/`unsafe`: no mode changed.
- Public renames following upstream (D16): `ModeKey`'s constructors take the `GHOSTTY_MODE_*` names
  (`ModeKam` is `ModeDisableKeyboard`, `ModeDecckm` `ModeCursorKeys`, `ModeSyncOutput`
  `ModeSynchronizedOutput`, `ModePasteEvents` `ModeKittyPasteEvents`, and 18 more), and the
  terminal data key `CursorStyle` is `CursorSgrStyle`. `GhosttyError`'s `ShortStruct` is gone, since
  no callback receives a sized struct (regression 4's case went with it), and `ResultCode` has
  `ResultUnsupported`. `SetGlyphProtocol` is documented as off in a new terminal, as 1.0 has it.
- Fixed, the silent changes no shape check catches, each with a numbered regression case that
  failed before its fix: an OSC window title is a `GhosttyString`, not a C string, so reading it as
  one stopped at an embedded NUL and could run past the title (regression 8); a cell with no colour
  of its own is `NO_VALUE`, not `INVALID_VALUE`, so every default-coloured cell threw `Invariant`
  (regression 9); a new formatter starts with trimming and the palette, cursor-style and hyperlink
  extras on, so every option is now set on every formatter (regression 10); a null scrollback byte
  limit restores its 10,000-byte default, so no limit is now `SIZE_MAX` (regression 11).
- Fixed: the version check asked build info for the nine `FEATURE_*` keys but not
  `KITTY_GRAPHICS`, which `-Dvt-features` also gates. A 1.0.0 built without it passed the check,
  and every kitty-image key then threw `Invariant` on its `UNSUPPORTED` (regression 12).
- The format goldens are unchanged. The feed benchmark's allocation is within the gate, each
  iteration about 2 KB more, from the version check's feature queries in every `runGhostty`.
- Refactored for idiom, with no change of behaviour beyond the fixes below. `feed` folds every OSC
  stop's events onto one strict accumulator and joins `WritePty` runs once. That is about 10% less
  allocation on the feed benchmark's prompts, and 30% less on its 4 KiB writes. Operations are
  built on `ownedIO`, `countOf` and `scoped`. Result switches, out-parameter reads, buffer retries,
  string marshalling, bit flags and palettes each have one helper, in
  `Ghostty.Effectful.Internal.Error` or `.Convert`. `OscTerminator` is defined once, in
  `Ghostty.Effectful.Event`. Breaking, in the public API:
  - `encodePaste` takes `Bracketing` (`Bracketed` or `Unbracketed`) rather than a `Bool`.
  - `modeNumber` takes `ModeFamily` (`AnsiMode` or `DecPrivateMode`) rather than a `Bool`.
  - The public enums derive `Ord`, and `GhosttyError`'s `Exception` instance is written out.
- Fixed: seven calls with a documented refusal switched on their result by hand. Five of them (a
  tracked reference's point, a grid reference for formatting, an OSC datum, a cell's colour,
  grapheme or hyperlink URI, and `feed`'s `vt_write_until`) threw `Invariant` for running out of
  memory where every other call throws `OutOfMemory`. Each now goes through the shared helper, which regression 13 checks. The
  render-hold callback's function pointer is also registered masked, like the others, so an
  asynchronous exception can no longer leak it: every pointer goes through
  `Internal.Callbacks.registerFunPtr`, which regression 15 checks makes it masked and records it. A
  key or mouse encoder whose options cannot be set is freed rather than leaked: both open through
  `Internal.Error.configured`, which regression 16 checks frees a handle whose configuration throws.
  Neither failure can be produced through the public API, so each case checks the helper.
- Fixed: every region parameter was phantom, so `coerce` took a handle out of its region
  without its constructor, and `withTerminal cfg (pure . coerce)` returned a terminal the region
  then freed (#15; on master before this branch). `Terminal`, `TrackedRef`, `RenderState`,
  `Frame`, `Row`, `KeyEncoder` and `MouseEncoder` declare their region roles nominal, as `ST`
  does, and `forgetRegion` rebuilds the record rather than coercing it. Regression 14 checks, with
  deferred type errors, that each coercion no longer type-checks.
- Fixed: `track` made the tracked reference and registered it with its terminal unmasked, so an
  asynchronous exception between the two leaked the reference (on master before this branch).
  Both now happen masked, in `Internal.Terminal.registerRef`, which regression 17 checks.
- `ghostty-effectful-bench` has a `Render` group (DESIGN.md §12.3): full frames of every cell on
  three screens, cursor and colours, and 24 frames of one new line each, gated like the feed.
  Measuring it found the refactor's per-cell readers 20% slower than before. The cause was local
  `Storable` helpers that GHC allocated as closures on every call, an `fmap` over the colour
  reads, and an unfold into a vector. All three are fixed: the render path is at parity in time
  and 2–4% under in allocation. The same fix in `getData` takes the feed's prompts to 161 MB.
- Fixed: a prompt mark C could not copy, or whose cursor it could not read, was thrown after any
  failure in a Haskell callback, wherever the two were in the stream (introduced with the C prompt
  marks, D18, before this reached master). C now records the failure's place as it records a mark's,
  and the drain throws whichever came first, which regression 18 checks. A drain interrupted by an
  asynchronous exception between emptying the Haskell buffer and clearing the marks left marks whose
  counts were against the emptied buffer, so the next drain placed them among its own entries; the
  drain now clears the marks first, so an interruption leaves the two agreeing. No test can time an
  exception into that gap. The regression-1 tests append through `pushPending`, counted, as every
  callback does, and the second is named apart from the first.
- A row's cell slots are one aligned allocation, not eight: 18 KB less a full frame of cells.
- Renovate keeps the CI's GitHub Actions current (`.github/renovate.json`, DESIGN.md §2.8, D22):
  digest-pinned, one grouped PR a week, minor, patch and digest updates merged once CI passes.
  Toolchain versions, Hackage bounds and the libghostty-vt, tree-sitter and Zig pins stay manual.

### M0: infrastructure

- Seven packages under one `cabal.project`, each a skeleton wired to its neighbours in §1.3:
  `canopy-prelude`, `ghostty-vt-ffi`, `ghostty-effectful`, `tendril`, `tree-sitter-ffi`,
  `tree-sitter-effectful` and `canopy`.
- libghostty-vt pinned at `c7f68a7f`. `scripts/build-libghostty.sh` builds it, and fetches a pinned
  Zig 0.17.1 when none is installed. The Zig dependencies `zig build` cannot get are fetched
  with curl (`scripts/prefetch-zig-deps.py`), because Zig 0.17.1's fetcher fails on some machines;
  only those `-Demit-lib-vt` needs, not ghostty's lazy app dependencies. The library is found through
  pkg-config at configure time.
  `ghostty-vt-ffi-test` checks that the linked build is the pinned one.
- The tree-sitter runtime is vendored at v0.27.1 (`scripts/vendor-tree-sitter.sh`).
  `scripts/gen-ts-shims.py` generates its 56 by-value shims, and CI checks them with `--check`.
- The prelude, the common stanzas and their check, hlint layering (§2.6 rules 1–7) with fixtures,
  ormolu, the Haddock floor, and CI (§2.8 steps 1–7).
- DESIGN.md §5A.2 and §14.2: the by-value function count is 56, not 46.
- DESIGN.md §3.1, §3.4 and §14.2: libghostty-vt's build info reports the library's `0.1.0-dev`
  with empty build metadata, not the app version. The build script now stamps the pinned commit in
  (`-Dlib-version-string=0.1.0-dev+<commit>`), and the identity test requires an exact match.
- Fixed, from review of the M0 PR:
  - An interrupted Zig download no longer leaves a `zig` without its `lib/` that the next run trusts:
    it unpacks beside its directory and is moved into place whole.
  - Interrupted prefetches no longer leave scratch directories inside Zig's package store.
  - `gen-ts-shims.py` finds the by-value structs in `api.h` instead of keeping a hand list, so a
    tree-sitter bump cannot add one that silently gets no shim.
  - `tree-sitter-ffi`'s sdist ships the vendored ICU and wasm libc licence files, and installs
    `tree_sitter/api.h` beside `tsffi_shims.h`, which includes it. Its C flags no longer fix `-O2`.
  - `ghostty-vt-ffi-test` compiles `GHOSTTY_COMMIT` in, so it passes when run from any directory.
  - §2.6 rule 4 no longer trusts `Main` (fixtures `ChildFromMain`, `ConcurrentFromMain`).
  - `GhosttyString`s are copied out by one function, `ghosttyStringBytes` (§3.3), in place of two
    copies; a null pointer is the empty string.
