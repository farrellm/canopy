# canopy

The application (`DESIGN.md` §6–§9): the library `Canopy.*`, the `canopy` executable, `canopy-test`,
and `canopy-e2e`, which runs nightly against real REPLs and is empty until M3. The pure core
(`Canopy.App.{Model,Update,Event,Command,View}`) may not import the IO subsystems (§2.6 rule 4), and
of `Ghostty.Effectful.**` it sees only the plain-value modules (rule 2, D25). `canopy` still prints
each component's version, M0's check that every package edge is wired. The C0 vocabulary is in:
`Canopy.Units` (spaces and positions) and `Canopy.Optics`. The library and `canopy-test` compile
with `effectful-plugin`, so `use #count` needs no type. `zoomMaybe`'s action sees only its target,
so it names nothing; `zoomMaybe'`'s may change the whole state, so it takes the state's type as a
required argument and names each operation's state (D48).

- **The child's PTY is `Canopy.Child.Pty`** (§6.2, M3.2), over the C shim in `cbits/canopy_pty.c`
  and `include/canopy_pty.h`; `Canopy.Ffi.Pty` is the only module that marshals its pointers
  (§2.6 rule 3, §10.6). The child is spawned, never forked, with every signal at its default, an
  empty mask, and only fds 0–2 (and 3 for a side channel) open: GHC's runtime holds a descriptor
  without `O_CLOEXEC`, so the shim closes the rest, which needs glibc 2.34. The child is reaped by a
  blocking `waitpid` on a thread of its own, so `canopy-test` and the executable are `-threaded`, and
  each spawn sets an ignored `SIGCHLD` back to its default. Every use of the master or channel goes
  through the PTY's `Guard`, which `close` waits on; the kill goes through a pidfd (Linux 5.3).
- `Test.Canopy.Child.Pty` runs real children (`sh`, `cat`, `stty`, `sleep`) and reads what the
  kernel holds about them from `/proc`. A child's descriptors are read only once it has said it
  runs (the dynamic loader holds its libraries open until then), and never of GNU `cat`, which
  opens a pipe of its own for `splice`.
