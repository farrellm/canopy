# Canopy — Implementation plan

The milestones of DESIGN.md §13, broken into steps. **Each step is one CR** (M6.13 and M6.14 are
lists of them): it builds with
`-Werror`, passes every CI step, adds its `CHANGELOG.md` line, and updates `DESIGN.md` in the same
commit if it changes a decision (§2.9). Section references (§) are to DESIGN.md.

M0 is done (PR #1), M1 (PRs #2–#13; the performance work of D18–D21 followed in PR #30), and M2
(M2.1–M2.15). M3 is under way (M3.1–M3.9). Steps are numbered `M<n>.<k>` and are in dependency order
within a milestone.

## Tracks

```
M1 ghostty ──────────┬──> M2 tendril (oracle steps) ──┐
M2 tendril (pure) ───┘                                ├──> M3 canopy ──> M4 canopy-side ──> M5 ──> M6 ──> M7
M4 tree-sitter binding (M4.1–M4.10) ──────────────────┘
```

- **M1**, **M2's pure layers** (M2.1–M2.2, M2.4–M2.7) and **M4's binding half** (M4.1–M4.10) depend on
  nothing but M0 and can proceed in parallel.
- M2's oracle steps (M2.3, M2.8, M2.9, M2.10) need M1's formatter, encoders and widths.
- M3 needs M1 and M2. M4's canopy half (M4.11 onward) needs M3. M5 needs M4.

## Every CR

- Haddock on every new export (100% floor); doctests where an example is the clearest spec.
- New modules are placed in their §1.3/§2.6/§6.1 layer. A new layering rule comes with
  `lint/fixtures/{reported,allowed}` cases.
- Goldens are read before they are accepted, and the commit says why the output is right.
- A bug fixed along the way gets a numbered regression case.
- An open check from §14.2 that the step resolves moves into the §14.2 table in the same CR.

---

## M1 — ghostty

Exit: formatter goldens; every typed key exercised (§13).

### M1.1 Layout test, full

- `ghostty-vt-ffi-test` parses `ghostty_type_json()` and compares every struct size and field offset
  with the `hsc2hs` values, for every struct `Ghostty.FFI.Types` binds (§3.4).
- An enum-coverage check: every value the binding names exists in the header.
- Structured so that later steps add a struct by adding one table row.

### M1.2 FFI: terminal

- `Ghostty.FFI.Terminal`: `new`/`free`/`reset`/`resize`, `vt_write`, `vt_write_until` with the
  boundary enum, keyed `get`/`set`, scroll viewport, grid refs and tracked refs.
- Every `GhosttyTerminalData`/`GhosttyTerminalOption` key and callback type as `hsc2hs` enums and
  structs (newtypes + `COMPLETE` pattern synonyms, §3.3).
- `safe`/`unsafe` decided per import, with the reason in the import's comment.
- Layout-test rows for every new struct.

### M1.3 FFI: render state, formatter, encoders, parsers, unicode

- `Ghostty.FFI.Render` (render state, row and cell iterators, dirty iteration), `.Format`,
  `.Encode` (key, mouse, focus, paste, size report, mode report), `.Parse` (OSC, SGR), `.Unicode`.
- The rest of the headers M1.2 bound in part (`screen.h`, `color.h`, `modes.h`, `osc.h`,
  `size_report.h`, `io.h`), and the output types of terminal keys that live in these headers:
  `GhosttySelection`, `GhosttyMouseShape`, `GhosttyKittyKeyFlags`, the `GhosttyKittyGraphics`
  handle, and `GhosttySgrUnderline` (the `int` in `GhosttyStyle`). M1.5 needs all of them. Each
  header's line leaves `ghostty-vt-ffi/coverage.txt` as it is bound.
- Layout-test rows for each. May be split into two CRs (render+format, encoders+parsers+unicode) if
  it reviews too large.
- Split: the first CR (PR #4) bound render.h, screen.h, selection.h and formatter.h whole, and
  generated the by-value shims. The second CR bound the encoders, both parsers, unicode, and the
  rest of the partly bound headers and output types; `coverage.txt` defers nothing to M1.3 now.
  **Done.**

### M1.4 `Ghostty` effect and scoped terminals

- `Ghostty.Effectful`: the `Ghostty` effect, `runGhostty` with the version check returning
  `Either VersionMismatch` (§4.7), the owner-thread check on every operation (§4.6).
- `GhosttyError`; `Invariant` thrown for results the header says cannot happen.
- `Ghostty.Effectful.Terminal`: `withTerminal` (rank-2 region, `bracket` release), `resize`, `reset`.
- Tests: handle released on exception; use from a forked thread throws; version mismatch refuses.
- `Ghostty` is statically dispatched, with one interpreter (DESIGN.md §4.2). Later steps add their
  operations as plain functions in their own modules, each starting with `owned`. The pin reaches
  the version check as the generated `ghosttyPinnedCommit`. **Done.**

### M1.5 Typed keys

- `TerminalData a` / `TerminalOption a` GADTs, one constructor per header row, `Maybe` where
  `NO_VALUE` is possible (§4.4); `getT`/`setT`.
- Tracked grid refs in the high-level API (blocks need them in M3).
- Test enumerates `[Some TerminalData]` (kept exhaustive by an incomplete-pattern match) and calls
  each on a fresh terminal. **Half of M1's exit condition.**
- Every header row has a constructor except the callback options and `USERDATA` (M1.6),
  `SELECTION` (M6.5) and `KITTY_GRAPHICS` (M6.15), and a test holds that list against the header.
  `ModeKey r` is indexed by whether the library accepts a reset default for the mode. Tracked refs
  are owned by the terminal's region, with an idempotent `untrack`. **Done.**

### M1.6 Events and `feed`

- C callbacks installed by the binding that only append to the terminal's `IORef` buffer (§4.5).
  The callback options and `USERDATA` stay out of `TerminalOption` (M1.5's key-coverage test lists
  them); the query answers become `TerminalOption` constructors here.
- `feed` over `vt_write_until … BOUNDARY_OSC_END`, attaching cursor position to each
  `SemanticPrompt`.
- `TerminalConfig` answers queries (colour scheme, DA, ENQ, XTVERSION, size); updatable via `setT`.
- Tests: event order across mixed OSC 133 / bell / title streams; query replies arrive as `WritePty`.
- Every callback is installed but `CLIPBOARD_READ` (reads answered empty). Whether clipboard writes
  are accepted is a seventh answer (`SetClipboardWrite`), since the header needs a reply before the
  callback returns. `resize` and `reset` return the events they cause. ENQ and XTVERSION answer in
  C. Capturing a render hold's frame is left to M1.7 (DESIGN.md §4.5). **Done.** (Since D20 and D21
  `feed` is one `vt_write` with no stops, and each callback reads what it needs inside itself.)

### M1.7 Render frames

- `Ghostty.Effectful.Render`: render state handle, `withFrame` (frame tag `f`), `dirtyRows`,
  `cells` copying into `Cell`/`Style`/`Rgb`/`Hyperlink`, cursor and palette.
- Tests: only dirty rows reported after a partial update; copied cells survive the next update.
- `withRenderState` is its own rank-2 region inside the terminal's. Frame and row data are typed
  keys (`FrameData`, `RowData`) held against the header, as M1.5's are. A frame that returns
  consumes its dirty state. A synchronized-output hold is captured by a C `RENDER_HOLD` callback,
  answering §4.5's question; hyperlink URIs are read from the terminal only while it is the frame's
  moment. Overscan is never requested (DESIGN.md §4.3). **Done.**

### M1.8 Formatter and goldens

- `Ghostty.Effectful.Format`: plain / VT / HTML of a terminal, a selection, a row range.
- tasty-golden goldens over canned VT streams (colours, wide chars, wraps, hyperlinks).
  **The other half of M1's exit condition.**
- A formatter is not a handle: `format` (the active screen, scrollback included) and `formatRange`
  (`Span`, `Block`, `WholeRows` in any coordinate system) each make, use and free one, so a range's
  untracked grid references cannot go stale (DESIGN.md §4.2). "A selection" is a span or block of
  caller's points; the terminal's own selection waits for M6.5. Goldens show control bytes visibly.
  Found on the way: a `History` point past the scrollback resolved to an active row, now refused by
  `track`, `moveRef` and `formatRange` (regression 6, DESIGN.md §4.4). **Done.**

### M1.9 Encoders, parsers, unicode

- `Ghostty.Effectful.Encode` (configured from a terminal's modes), `.Parse`, `.Unicode`.
- `paste` returns `Either Rejected` (§4.7).
- Unit tests per encoder; these are M2's oracles.
- Key and mouse encoders are scoped handles, each owning the event handle it fills in, configured
  by an options record or from a terminal; their inputs are plain values in
  `Ghostty.Effectful.Input` (`Key` held against the header, `Mods` with a side only for a held
  modifier). Reports, `encodePaste` and the parsers make and free what they use in the call
  (DESIGN.md §4.2). `paste` reads through a C MIME reader and returns its bytes as a `WritePty`
  event. Found on the way: the Kitty encoder finds a text key by its unshifted character, so M2.8's
  generator must set it (DESIGN.md §11.2). **Done.**

### M1.10 First benchmark and CI step 8

- `tasty-bench` `feed` throughput benchmark in `ghostty-effectful`.
- Committed allocation baseline; CI step 8 gates allocation, reports time (§12.3, §2.8).
- Five 1 MiB streams (plain, SGR, wide and combining text, an OSC 133 transcript, plain in 4 KiB
  writes) and an empty terminal's life, each iteration a whole `runGhostty`-open-feed-free.
  `scripts/check-allocation.py` is cassini's, with a 4 KiB slack: the streams that allocate nothing
  per byte move by up to 1.3 KB between runs. The OSC 133 transcript costs about 3.2 µs and 2.9 KB
  per stop, recorded in DESIGN.md §12.3. **Done.**

### M1.11 libghostty-vt 1.0.0

- Move the pin from commit `c7f68a7f` to libghostty-vt's first stable release, `1.0.0`
  (`ghostty-vt-ffi/LIBGHOSTTY_VT_VERSION`), built offline from the minisign-verified release
  tarball and its deps tarball (DESIGN.md §3.1, D14); `prefetch-zig-deps.py` and the git build go.
  `--release` builds for the baseline CPU (D17).
- Regenerate the binding against 1.0's ABI freeze: `INVALID = 0` in every key enum, setters that
  return results, one `uint8_t` buffer shape, frozen `GridRef`/`Selection`/`Style` and callback
  payloads, keyed formatter options, the merged `GhosttyCursorStyle` and `GhosttyImageLayer`, the
  renamed modes. Six shims go, two come (13 bound). Every bound function's doc was re-read for
  `safe`/`unsafe`; no mode changed.
- The version check compares `ghostty_version()`, the headers' `GHOSTTY_VT_VERSION` and every
  optional feature with the pin, exactly (D15, D-deferred-11).
- The silent changes, each a regression case that failed first: the OSC title is a
  `GhosttyString` (regression 8), a cell's absent colour is `NO_VALUE` (9), a new formatter's
  defaults are not canopy's (10), and a null scrollback byte limit restores the 10,000-byte default
  (11). `ShortStruct` goes with the sized payloads; `ResultUnsupported` arrives. Public renames
  follow upstream (D16). Goldens unchanged; allocation within the gate. **Done; M1 complete.**

---

## M2 — tendril

Exit: decoder roundtrip and render-diff properties pass; `tendril-demo` usable as a daily readline.

### M2.1 Unicode tables

- `scripts/gen-unicode-tables.py`: pinned UCD version → `Tendril.Text.Unicode.Tables` (grapheme
  break, extended pictographic, `InCB`, East Asian width), committed; `--check` mode in CI like the
  tree-sitter shims (§5.3).
- The UCD version is libghostty-vt's (18.0.0; its uucode's files are unicode.org's, byte for
  byte), fetched into `_deps/ucd/` against pinned sums. The width is libghostty-vt's rule, not East
  Asian Width alone, so the tables carry one width per code point computed from General_Category,
  Default_Ignorable, Emoji_Modifier and the grapheme-break classes too, and an emoji-variation-base
  flag for M2.2's VS15/VS16 widths (DESIGN.md §5.3). Two byte stages read with `indexMaybe`, no raw
  memory read (§10.6). The generator writes a digest per property over every code point, which
  `tendril-test` recomputes. A probe of `width` against `codepointWidth` agreed on every code point;
  M2.3 keeps it as the test. **Done.**

### M2.2 T0 text

- `Tendril.Text.Units` (`Offset (u :: Unit)`, no `Num`), `.Buffer` over `text-rope`, `.Grapheme`
  (UAX #29), `.Width`. `StrictData` (§10.7).
- `type role Offset nominal`, and a test that coercing one unit into another does not type-check
  (§10.1, D30). The same for every later type with a parameter that carries a guarantee.
- Tests: UCD `GraphemeBreakTest.txt` conformance; unit conversions round-trip.
- First QuickCheck suite: restore the fixed `QUICKCHECK_SEED` / `--quickcheck-replay` in CI.
- `Offset` is abstract (`offset`, `fromOffset`), so no user has the constructor that would let
  `coerce` unwrap it whatever the role; the role test fails with the annotation removed.
  `Tendril.Text.Buffer` converts between `Byte`, `Utf16`, `CodePoint` and `Grapheme` totally
  (`Nothing` past the end or inside a unit), through a `BufferUnit` class; `Column` is not one,
  since a column is a place on a row: `Tendril.Text.Width` measures text, in grapheme-cluster mode
  (2027) or not. The conformance cases are generated into the test suite by
  `gen-unicode-tables.py` from the pinned `GraphemeBreakTest.txt`; 851 of 853 pass as written, and
  two (lines 844–845, a skin tone after a letter) pass with the first tailoring's break below, as
  in uucode's own test. So `.Grapheme` is UAX #29 as libghostty-vt tailors it, not UAX #29 alone.
  At 18.0.0 GB9c no longer needs a consonant before the linker. A probe against libghostty's `graphemes` found its two tailorings
  of UAX #29 (an emoji modifier continues only a modifier base; a stray variation selector is
  invisible to the rules); tendril copies them, and the tables gained three flags for them and for
  the cluster width (D33, DESIGN.md §5.3). The probe then agreed on a million generated texts;
  M2.3 keeps it as the test. CI runs `tendril-test` alone with the seed. **Done.**

### M2.3 Width oracle

- `tendril-test` gains its test-only `ghostty-effectful` dependency (§1.3, rule 2's allowed edge).
- Widths agree with libghostty for every codepoint and a cluster corpus (§11.2).
- The dependency was already there: M0 added it to check the oracle links. `Test.Tendril.Text.Oracle`
  compares `width` with `codepointWidth` on every code point, and clusters with their widths (and a
  text's width with mode 2027 on) with `graphemes`, on a corpus of 42 texts and on 100,000
  generated texts without controls, whose clusters the header leaves unspecified (about two
  seconds). Everything agreed on the first run; making VS15 widen a cluster fails both. **Done.**

### M2.4 T1 editing

- `Tendril.Edit.Command` (`Command app m` indexed by `ModeKind`), `.Motion`, `.KillRing`,
  `.Selection`, `.Register`; `EditorState` and command application.
- Properties: cursor always on a grapheme boundary; rope metric invariants preserved (§11.3).
- Answer D-deferred-13 before the motions land: `'Grapheme` conversions segment the whole buffer
  today, so decide between cached boundaries and a cluster metric in the rope, with a benchmark
  on a large paste.
- D-deferred-13 is answered by neither option (D34): positions are code point offsets kept on
  cluster boundaries. A boundary near one is found by segmenting from the nearest code point after
  which the segmenter's state is independent of what came before, so an edit reads the text near
  it. `tendril-bench` found the larger cost elsewhere. `text-rope` splits a chunk by walking it, and
  its `fromText` makes one chunk, so the buffer is now built in chunks of 4,096 code points. On a
  1 MiB paste, an edit or motion takes 0.4–52 µs, against 0.17–8 ms with one chunk. The whole-buffer
  grapheme conversion takes 143–151 ms. CI gates the suite's allocation.
- T1's state is `EditState`, in `Tendril.Edit.Command`, since `EditorState` is M2.11's T6 type,
  which will hold it with the undo tree, history and revision. `apply` returns `Nothing` for the
  editor's commands. The vi and Helix commands come with their keymaps (M6.1, M6.2). Beyond §5.4's
  list, T1 adds Emacs's mark and region, yank-pop and registers. The mode index's role is
  nominal. **Done.**

### M2.5 Undo tree

- `Tendril.Edit.Undo`: tree, coalescing by command kind and time.
- Properties: undo/redo inverse; branches reachable.
- `Undoable` is an `EditState` with its tree, and `edit` runs a command on both (D35). A step is
  two snapshots of the persistent rope, before its first edit and after its last, so undo and redo
  restore exactly. A command changed the text when `EditState`'s new `version` moved, which the
  editor's revision will follow; a command that changed nothing (a deletion at the start, a yank-pop
  round a ring of one) is no step. Typing one cluster at a time and single-cluster deletions back or
  on coalesce within a second, unless anything came between; time is an argument, so M2.11's `step`
  takes one. Undo restores the cursor from before the step, redo from after it, and both end a run
  of kills and a yank's claim. `earlier`/`later` (vim's `g-`/`g+`) reach every branch; they are
  functions until M6.1/M6.2 bind them. **Done.**

### M2.6 Keymaps: trie and Emacs

- `Tendril.Keymap` (`Trie KeyChord (Command app m)`), `Tendril.Keymap.Emacs`.
- Built-in keymaps are mode-checked at compile time.
- A `KeyChord` is a logical key (W3C `key` names; tendril cannot see ghostty's physical codes) and
  its modifiers in one normal form, which M2.7's decoder must reach: a character key's chord is the
  character with shift applied (`chord` applies it to a letter and keeps it on any other character), Enter/Tab/Backspace/Escape are never control
  characters, and Alt is never an ESC prefix (D36). No bound sequence is a prefix of another, so
  lookup (`Bound`, `Prefix`, `Unbound`) needs no timeout, and `conflicts` returns, as values for
  M6.2's decoder, each binding a later one replaced (`keymapWithConflicts` gives both from one fold, and `printableStarts` the bindings that break D36's printable rule). `Keymap app m` is a synonym over `Command`'s nominal mode; tests hold that
  neither a coercion nor binding a `'ViNormal` command into the Emacs keymap type-checks. A
  printable chord starts no binding: `typed` gives the text the editor inserts for it when no
  prefix is pending. The Emacs keymap
  binds every command that exists. Up and C-p are `Move LineUp`, and M2.11's editor recalls
  history when one does not move, on the first line (M-p and M-n always do). C-d is `Delete
  NextCluster` (M2.11 makes it `DeleteOrEndInput`, D40, on which the editor ends an empty input); C-c is the editor's,
  not a command. Registers' commands
  and a quoted insert take the next key as an argument, so they wait for M2.11. Tab's menu and
  C-r's search come with their widgets in M2.12. **Done.**

### M2.7 Input decoder

- `Tendril.Term.Input`: incremental pure decoder — legacy with ESC timeout, CSI-u / kitty with all
  flags, modifyOtherKeys, bracketed paste, SGR and SGR-pixel mouse, focus, terminal replies (§5.7).
- A legacy 0x08 is C-h, never C-Backspace, though many terminals send C-Backspace as it; and 0x7F is
  Backspace, never C-? (D36).
- A character key gets the shifted character the terminal reports (legacy's byte, kitty's alternate
  keys, which the decoder requests) and its shift cleared; only where none is reported does the
  chord keep shift, as `C-S-/` (D36).
- Unit tests per encoding.
- The decoder has no clock (D37): it holds bytes that may start a longer sequence, `waiting` says
  so, and the driver calls `expire` after its timeout, which reads them as keys (a lone ESC is
  Escape, `ESC [` is `M-[`). A paste waits with no timeout, kept in pieces. `CSI 1 ; m R` is a
  cursor position report when `expectCursorPosition` says one is due or its row is not 1, and F3
  otherwise; `setPixelMouse` says whether SGR reports are pixels. Caps Lock (kitty's) gives a
  letter its other case only with no other modifier; hyper, meta, the locks, kitty's associated
  text and base key are the event's, and `keyText` is what an event types. `Key` gains Begin, the
  lock keys, Print Screen, Pause, the menu key, media and modifier keys; the keypad's keys are
  logical. Replies: DA1, DA2, DECRPM, kitty flags, cursor position, OSC 4/10/11/12 colours, OSC 52
  (base64 decoded), XTVERSION, the colour scheme, XTWINOPS sizes; in-band resize is `Resize`. A
  sequence it does not know is `Unknown` with its bytes. A property holds that bytes decoded in
  pieces give the events decoded whole. Read from ghostty's encoders for M2.8: it sends Help and
  the menu key as F15's and F16's `CSI 28 ~`/`29 ~` (read as F15, F16), and SGR-pixel positions
  from 0. **Done.**

### M2.8 Decoder roundtrip

- Property: random key/mouse events under random modes, encoded by libghostty, decoded by tendril,
  come back equal (§11.2). **Half of M2's exit condition.**
- `Test.Tendril.Term.Roundtrip`. "Equal" is what the mode can carry: the test's model of each
  encoding gives the event in D36's normal form, or names why the mode cannot carry it (super or a
  release outside kitty, alt without mode 1036, xterm's C0 table, Caps Lock with a modifier
  outside kitty, modifiers on the legacy keypad, DECBKM's Backspace, shift alone as an
  xterm-like `CSI u`), and then the bytes must still decode cleanly (DESIGN.md §11.2). The model
  was checked exhaustively first, on 2.6 million key, modifier, lock, action and mode
  combinations; the property runs 100,000 keys and 10,000 SGR and SGR-pixel mouse reports. It
  found two decoder bugs: regression 39's xterm reading took kitty's releases, repeats and keypad
  codes (regression 40), and a keypad key's base layout key repeated the key (regression 41).
  libghostty-vt 1.0 encodes no media key, no menu key under kitty and no mouse button past 9, so
  the unit tests alone cover those (§14.2). **Done.**

### M2.9 T4 layout and screen goldens

- `Tendril.Render.Style`, `.Doc`, `.Layout`, `.Grid`.
- Golden harness: emitted VT fed into a headless libghostty terminal; golden = plain screen + style
  dump (§11.2).
- The goldens need tendril's own VT, so `Tendril.Term.Output` starts here with `paint`, a grid drawn
  whole; M2.10 adds the diff and 2026. A `Grid` is abstract and is what the host shows (D38): `grid`
  blanks whatever the host would draw otherwise, and the layout measures text by `pieces`, what
  libghostty-vt's `print` draws. Beyond the ten goldens (which also map each row's cells, since
  plain text cannot show widths), a property paints generated documents at any width in either
  width mode and reads them back cell for cell. It found that `print` is not the segmenter: a code
  point below U+0100 never joins, a cluster's leading zero-width code points are dropped, one column
  wide nothing joins, a cluster wide until a VS15 wraps from the last column, a stray variation
  selector is in no cell (with a different rule without 2027), and a glyph joins a blank's space
  before it (DESIGN.md §5.6, §14.2). **Done.**

### M2.10 Diff and output

- `Tendril.Render.Diff`, `Tendril.Term.Output` (synchronized output 2026 when supported).
- Property: render A, then diff A→B, equals render B from scratch, as ghostty screens.
  **The other half of M2's exit condition.** M2.9's `paint` is the render from scratch, and its
  property's generators and `Test.Tendril.Render.Host` serve this one.
- A grid taller than the screen (DESIGN.md §5.6): the diff takes the screen's height and draws a
  window of the grid that high holding the cursor's row, its offset kept beside the previous grid
  and moved only when the cursor would leave it. M2.9's `paint` scrolls the grid's first rows into
  the host's scrollback, out of reach, and puts the cursor too low (found in review of M2.9). The
  property generates grids taller than the host and checks the cursor and that the scrollback
  gains nothing.
- `Diff` is pure T4 and sends no bytes: `scroll` places the window and `changes` gives each
  changed row's cells (split across more than four unchanged ones, a wide glyph with its tail,
  trailing blanks erased); `Output`'s `frame` draws them over a `Region`, the window last drawn
  and where the host's cursor is, by relative moves, `EL` and `ED`, in 2026 or with the cursor
  hidden, and sends nothing for no change (DESIGN.md §5.6). `Grid.window` cuts the window. The
  property draws two to four grids, each like the one before, at any width, height and width mode,
  and after each frame compares the host with a fresh one painted with that frame's window:
  cells, cursor and text (so the scrollback stays empty), 10,000 cases a run and 200,000 once. It
  found a changed wide glyph whose equal tail was left out of its span (regression 50), and that
  libghostty-vt blanks the cell after a cluster wide until a VS15 in the cluster's style, which a
  span must then redraw (regression 51). A box below the cursor is kept in the window with it,
  as much as fits (the grid's `reach`, regression 53), which `tendril-bench`'s `Render` group
  found. Three screen goldens: a menu closing below output, a window following the cursor, and a
  menu opening below a prompt on the screen's last row. A resize is
  the driver's (M2.13–M2.14): a grid of another width is drawn whole. **Done; M2's exit
  properties both pass.**

### M2.11 Editor core

- `Tendril.Editor`: `EditorState`, `Plugins` with its defaults, `Request`, `Answer`, and
  `step :: Plugins -> Time -> EditorInput -> EditorState app -> (EditorState app, [Request app])`
  (§5.5, §5.8, D25), its `EditState` and undo tree held as `Tendril.Edit.Undo`'s `Undoable`. Pure: it comes before the widgets and the driver, which are built over it.
- Tests, with no thread: an answer for an old revision is dropped; after a `NotReady`, later input
  is held and replayed in order when `Validated` arrives.
- `Revision` is the edit state's `version` paired with a count of the undo trees started (one per
  input, per history entry recalled, and per return to the input browsed over), since a return puts
  back an older version (D39); a property drives random sessions, history included, and holds that
  revisions only grow and one revision is one text, and that a hint for any earlier revision is
  dropped. History is browsed by paged `HistoryQuery`s (64 entries) named by the revision browsing
  started at; a move past the entries recalled waits for the answer. The editor's keys are in
  `step`: C-c (`Interrupt`), C-d on an empty input (`EndInput`), up and down past the first and
  last line (history). `Request` gains `EndInput`, `Interrupt` and a revision on
  `EditExternally`, answered by `Edited` (one undo step, `ReplaceAll`). The commands M2.6 left
  for the editor arrive: `QuotedInsert` (C-q) and `AskRegister` (C-x r s, C-x r i) read the next
  key. `Invalid` keeps the input and shows its reason until the text changes; the default
  `enclosing` is the nearest brackets. `Plugins` take tendril's `Buffer`, not `text-rope`'s
  `Rope`. **Done.**

### M2.12 T3 widgets

- `Tendril.Widget.Prompt`, `.Menu`, `.Hint`, `.Popup`, `.Search` (incremental history search), and
  the renderer from an `EditorState` to the live region's `Doc`.
- Screen goldens per widget.
- The widgets are pure values the editor holds, and while the menu or a search is open the editor
  reads a key by the command it is bound to at the keymap's root, so they follow any keymap (D41).
  `Command` gains `OpenMenu` (Tab), `HistorySearch` (C-r, C-s) and `ReplaceRange`, a completion's
  edit. Tab opens on the completions in hand or asks for them, and puts in a lone candidate at
  once. A search sends its text with the history query (`HistoryQuery`'s new `matching`), drops
  repeats, and leaves the input alone until a match is taken, as an undo tree of its own. A motion
  forward from the end of the input takes the hint, as fish does (M6.13's history suggestions use
  it). The renderer is `Tendril.Editor.View`'s `view`, given the host's width mode, since it
  measures the prompt and the menu's columns. Eight screen goldens in `Test.Tendril.Widget`, and
  the revision property's sessions now open menus and searches. The menu is drawn below the cursor, not below the
  start of the text it replaces, since `Doc` places a box by the cursor or a cell, not by a place
  in the text. **Done.**

### M2.13 Terminal I/O

- `Tendril.Term.Tty`: raw mode under `bracket`, restored on `SIGTSTP`/`SIGCONT` and fatal signals;
  size and SIGWINCH.
- `Tendril.Term.Caps`: probing with DA1 sentinel, kitty keyboard, 2026, 2027 (§5.7).
- `Caps` is pure and `Tty` does its IO (D42): `queries`, `heard` and `complete` (DA1's reply),
  and from what was heard `sync`, `widthMode`, `kittyKeyboard` and `modes`, the bytes that turn on
  the kitty protocol (pushed, flags 5), 2027 where settable and bracketed paste (2004, also asked),
  and put them back, leaving a mode the host had set alone. `Tty` gives `withRaw` (prompt_toolkit's
  raw mode, output processing kept), `useModes`, `suspend`, `size` (`TIOCGWINSZ` packed into one
  integer by a C function, so no raw pointer, §10.6), `onResize`, `write`, `receive` with a timeout,
  and `probe`, which returns the keys typed ahead with the replies. A stop sends the modes off and
  restores the cooked terminal, and the return puts both back and runs the caller's redraw; `SIGHUP`,
  `SIGTERM` and `SIGQUIT` restore and then kill; `SIGINT` stays GHC's. `Test.Tendril.Term.Tty`
  plays the host on a pseudo-terminal and sends the stop and the fatal signal to a forked child in a
  process group of its own (a stop to an orphaned group is discarded); each fails with its restore
  taken out.
- A resize (D43, DESIGN.md §5.6): `Output.resized` returns the cursor to the region's first row
  after the host's reflow (`Rewraps`) or cut (`Truncates`), erases below, and starts from nothing
  drawn, so the next frame is whole; a frame erases a row from its trailing blanks, never later, so
  the host holds no written space past them, which it would rewrap. `Caps` asks for and turns on in-band resize reports (2048). A
  property holds `resized` against libghostty-vt's reflow at any pair of widths: it found that a
  written space counts, that an erase with no cells starts at the cursor's column, and where
  libghostty-vt keeps a cursor that was on a wide glyph that moved. Left to M2.14: queueing the
  `SIGWINCH` event and coalescing a burst, choosing `Rewraps` or `Truncates`, and checking the
  region's first row with a cursor position report. **Done.**

### M2.14 Driver, effects and history

- `Completer` and `History` effects with trivial interpreters; append-only file history (§5.5).
- `Tendril.Effect` (`LineEditor`), `Tendril.Run` (`runLineEditor`: `step` driven from the keyboard,
  answering its requests through the effects, the completer on its own thread), `Surface` with
  `live`/`commits` (§5.6).
- Test: a scripted completer that answers late.
- `Tendril.Effect` has the three effects (D45, DESIGN.md §5.5, §5.8). `Completer`'s operations
  (`Completions`, `Suggestion`) carry the request's revision, which the history completer passes to
  its queries. `runCompleterFromHistory` completes the word at the cursor from the history's words
  and hints the rest of the newest entry that starts with the text; `runHistoryFile` reads its file
  once and appends each entry, one to a line with backslashes and line feeds escaped;
  `runHistoryPure` is a list in shared state. `Tendril.Run`'s `runLineEditor` holds raw mode, the
  probe's modes, an input thread (decoder and escape timeout), a completer thread (asking only the
  newest request of each kind) and the `SIGWINCH` handler for its whole body, so keys typed ahead
  are kept; the editor's thread steps a burst of events and draws one frame, behind a screen lock
  so a commit may come from any thread. `Output` gains `commit` (erase the region, print above it,
  draw it again, in one write), which also ends an input; `Tendril.Render.Doc` gains
  `Surface`. M2.13's leftovers: a burst of `SIGWINCH` read together is one resize, and the host's
  reflow is the `reflow` setting, `Rewraps` by default. The cursor position report is not sent:
  D-deferred-16 is restated with a new trigger. `Test.Tendril.Run` drives sessions on a
  pseudo-terminal, read back through a libghostty host: inputs and type-ahead, C-c and C-d,
  history, commits during and between inputs, a resize, and the gated completer, whose late answer
  is dropped once the text has moved on and taken while it has not. **Done.**

### M2.15 `tendril-demo`

- A usable readline: Emacs keys, history file, word completion, ghost hints, commits from a timer to
  show the external printer.
- Manual check written up in the CR: used as a daily readline. **M2 exit.**
- `tendril/demo/Main.hs` (its command line and validator in `Tendril.Demo`), over `runLineEditor`
  with `runCompleterFromHistory` and `runHistoryFile`: the history in
  `$XDG_STATE_HOME/tendril/history` (`--history FILE`, `--no-history`), each input printed back as
  `=> …` (its prompt's `afterSubmit`, D46), and `--tick SECONDS` committing from a timer thread. Its validator makes an input with an
  unclosed bracket, or a last line ending in a backslash, `Incomplete`, so Enter continues it,
  indented two columns a bracket (DESIGN.md §5.1). The manual check drove it on a pseudo-terminal:
  hints taken with Right, Tab's lone completion, C-r with Escape back to the input, continued lines,
  C-c, a resize narrower with wrapping, Up recalling a multi-line entry, C-d, and the file's escaped
  entries and 0600 mode. Daily use is the reviewer's to confirm. **Done; M2 complete.**

---

## M3 — canopy, generic

Exit: rlwrap parity and better — output while typing, progress bars, `help()` pager, Ctrl-C; §12.1's
budgets met, or each miss recorded (§13).

### M3.1 C0 vocabulary

- `Canopy.Optics` (`use`, `.=`, `%=`, `zoomMaybe` over static local state), `Canopy.Units`
  (`Pos space u`, `Space`).
- `Canopy.Units` re-exports tendril's `Unit` and `Offset` and adds `Space`, an abstract `Line space`
  and `Pos space u`: read by record dot (`HasField`), updated by `#line` and `#col`, which keep the
  space and unit. `Line` and `Pos` are nominal, with coercion tests; the `Line` one fails with its
  annotation removed. Effectful's `State s :> es` has no functional dependency, so a label cannot
  fix `s` (nor can effectful's own `get`): `canopy` compiles with `effectful-plugin` (D48). It runs
  before a label's type is solved, and gave a bare `get` in a zoomed action the outer state, so
  `zoomMaybe`'s action is rank-2 and sees only its target. `zoomMaybe'` lets the action change the
  whole state: it takes the state's type as a required argument (`zoomMaybe' (type Model) …`), its
  action names each operation's state, and it writes the part back into the state as the action
  left it. M3.4 drops `zoomMaybe'` if no handler needs it. **Done.**

### M3.2 PTY

- `cbits/` shim + `Canopy.Ffi.Pty` + `Canopy.Child.Pty`: `posix_openpt`, `posix_spawn` with
  `POSIX_SPAWN_SETSID`, winsize, `tcgetattr` from the master (§6.2).
- A side-channel pipe when the launch asks for one: its read end is the child's fd 3 (§6.2, §7.5).
- The spawn resets signal dispositions and the mask (`SETSIGDEF`, `SETSIGMASK`), sets the working
  directory with `addchdir_np`, and opens the master `O_CLOEXEC` (§6.2).
- Tests: child is session leader with a controlling tty; termios changes visible from the master;
  the child reads a frame from fd 3; the child has `SIGPIPE` at its default, an empty mask and the
  launch's working directory.
- `Canopy.Ffi.Pty` alone marshals the shim's pointers; `Canopy.Child.Pty` is plain `IO` over it:
  `spawn`/`withPty` (a `Spawn`: program, arguments, the whole environment, directory, tendril's
  `Size`, a side channel or not) returning `Either SpawnError`, `close` (hang up, a second's grace,
  then `SIGKILL`), `awaitExit` and `exitStatus` from a reaping thread, `readSome` and `writeAll`
  over the nonblocking master, `resize`, `termios` (read through `unix`'s `tcgetattr`, no C) and
  `writeChannel`. The terminal starts with `IUTF8`. GHC's runtime does not ignore `SIGPIPE`, as
  DESIGN.md §6.2 said (it catches it, and `exec` resets that), so the test makes the case itself:
  the test ignores `SIGPIPE` and the spawning thread blocks `SIGUSR1`. The test of what fds the
  child holds found GHC's runtime holding a pipe without `O_CLOEXEC`, which every child inherited:
  the spawn closes every descriptor above the child's own (`addclosefrom_np`, glibc 2.34), and
  musl's check gains it (§6.2, §14.2). Each guard's test fails with the guard taken out. **Done.**

### M3.3 Child effect and fake REPL

- `Child` effect (`Send`, `SendUnechoed`, `Submit`); `runChildPty`, `runChildScripted` (§6.3). A
  reader and two writer threads (terminal, side channel) for each child: no write on the owner's
  thread (D28).
- `canopy-fake-repl` test executable: echo REPL emitting OSC 133, reading its inputs from the
  terminal or, with a flag, from fd 3 (§11.4).
- Tests: real PTY path against the fake REPL; a submission larger than the PTY's buffer, sent
  while the child is writing, does not deadlock.
- Checks left by M3.2's simplify review, each settled by measurement, not by guess:
  - A `canopy-bench` with an allocation baseline (§12.3) over the reader thread on a busy child.
    `readSome`'s `fdRead` keeps a pinned 4 KiB block per read, even one of a byte of echo, and
    is a safe call on a descriptor that never blocks. If the bench shows it, read with an unsafe
    import into a buffer the `Pty` keeps and copy out what was read (or copy a short read into a
    fresh `ByteString` first, the cheaper step).
  - Whether `termios` runs once a key. It allocates a `termios` and makes six reads through unix
    each call. If it is once a key, read it once a line or a submission first; one shim call that
    packs the flags in a word only if that is not enough.
  - `close`'s second of grace makes the test that kills a child ignoring the hang-up take a
    second. Leave it unless `canopy-test` grows slow; a shorter grace would need an export the
    tests alone use.
- `Canopy.Child` holds the effect and both interpreters; its plain values are `Canopy.Child.Model`,
  the one module of the child the core may import (a lint rule with fixtures, D49). `Spawn`
  returns `Either SpawnError ChildId` and takes a `Launch` (which `Canopy.Child.Pty`'s `spawn`
  now takes too, with the size, in place of M3.2's `Spawn`). `runChildPty` hands `ChildEvent`s
  (`Output`, `TermiosChanged`, `Failed`, `Ended`) to a sink called only from each child's reader
  and writer; `runChildScripted` plays `Script`s of `Step`s and fails with a `ScriptError` on
  anything it did not expect. `Signal` waits for a use (M3.11). The fake REPL reads lines, or
  frames with `--channel`; `flood N` and `exit N` drive the tests. The deadlock test sends 1 MB
  while the child floods 20,000 lines into a queue of one event, and the sends must return
  within two seconds.
- The measurements: a key's echo cost 16 KB, most of it `fdRead`'s pinned 4 KiB and the
  `IOException` built for the `EAGAIN` before each wait. Reads now go through a shim
  (`canopy_pty_read`, unsafe) into a buffer the PTY keeps: 4.8 KB a key, and 1 MiB of output
  5.5 MB from 11 MB. A settings read is 1.5 µs and 600 bytes, so it stays once a read. The
  output benchmark's allocation follows the kernel's reads and moved by up to 10%, so it is
  reported and not gated (DESIGN.md §12.3).
- Found on the way, for M3.8: under load, text sent with `SendUnechoed` was echoed. The line
  discipline reads a write after it returns, and the restore came first (§14.2). **Done.**

### M3.4 App core and shell

- `Canopy.App.Event`, `.Command`, `.Model`, `.Update` (pure), `ChildState` with its `InputFocus`
  (§6.4). The model holds no region-tagged value (D25): tracked refs stay in `Canopy.App.Interpret`.
- `Canopy.App.Run`: feeder threads on one bounded STM queue; the event loop written against a row
  with neither `Concurrent` nor `IOE` (§4.6). `Canopy.App.Interpret`, `Canopy.Cli`.
- hlint rule: no wildcard `_ ->` in `Canopy.App.Update` (§10.4), with fixtures. (§2.6's rules 2 and
  4 for the core and the view, and their fixtures, landed with D25.)
- Test: `update` on hand-written event sequences.
- `update` is total over `Event`, the terminal's events and the editor's requests: it steps
  tendril's `step` (answering `WantValidity` itself) and turns each request into a `Command`
  (`AskHistory`, `AskCompletions`, `AskHint`, `Remember`, `CommitDocs` of the submitted input).
  `ChildState` has `Starting` (spawning, or started), `Ready`, `Busy` with its `InputFocus` (always
  `TypeAhead` until M3.7) and `Exited`; `Querying` and `Paging` come with M5.5 and M3.12. Until
  M3.5's framing a child is at a prompt at OSC 133's primary `A`, an input is its text and a line
  feed on the terminal, and one submitted while the child is not at a prompt is queued and sent at
  the next. The terminal's replies (`WritePty`) go back to the child; C-c interrupts a busy child
  and drops the queue; C-d on an empty input sends the child's `VEOF`, after any queued
  inputs; the child's exit ends the session, and canopy exits as the child did (127 if it never
  started).
- The loop reads and draws through a `Host` effect (`Canopy.App.Host`, D50), real over the bounded
  queue and tendril's `Output`, scripted for tests; a command reports what it found as events,
  which the loop steps before the next it read. `Test.Canopy.App.Run` runs a whole session through
  the loop with a scripted host and child and a real libghostty terminal. The live region is the
  editor alone until M3.6's view; the child's output is fed to its terminal and not yet drawn.
- The wildcard rule is `lint/check-wildcards.py`, not hlint, which cannot match any alternative of
  any case (§10.4). `zoomMaybe'` went: `update` is a pure function, and nothing zooms (D48).
  Checked by hand on a pseudo-terminal against the fake REPL: an input, the next prompt, C-d and
  the exit status; and a program that does not exist. **Done.**

### M3.5 Profiles and OSC 133 framing

- First, in a CR of its own, before profiles build `Launch` values: `Launch` holds its arguments and
  environment as `ByteString`, and `Canopy.Cli` reads both as raw bytes, so what is not UTF-8
  reaches the child unchanged. A regression case beside 112, with the byte `0xE9` in an argument and
  in a variable. **Done** (regression 118, §6.3).
- `Canopy.Profile` type (§7.1) and `Canopy.Profile.Builtin.Generic`; `Detector`s, and choosing a
  profile from the command and the project in `Canopy.Cli`.
- A block's status, from `D` or a profile's recogniser, `Unknown` otherwise (§7.3, D32).
- `Canopy.Session.Frame`, `.Block`, `.Store`: the commit watermark, one tracked ref;
  a block's content captured as it is committed (§7.3, D23). `C` and `D` are taken from a child that
  sends them and derived otherwise; deriving `C` from the echo is finished in M3.8.
- A repeated `A` is not a new prompt: a shell sends it again when it redraws one, and M3.4 takes any
  primary `A` from a busy child as the next, so a queued input can go out early. For a child that
  has sent a `C` or a `D`, a busy child's `A` counts only after a `C` or `D` since the submission, or on
  a row below the commit watermark (regression 123).
  M3.4's rule stays until M3.8's echo for a child that has sent only `A` and `B` (ghci), and for an
  empty submission, for which a shell may send neither. A test: from a child that has sent a `C`,
  `A` twice with two inputs queued sends one.
- An input of several lines may get a prompt after each. A `C` at a prompt makes the child busy again
  (M3.4, regression 116), but from a child that sends only `A` and `B` the first of those prompts
  still reads as the end of the input, and C-c does not reach the lines after it. Such a child needs
  M3.8's echo to tell which prompt is the last.
- A continuation prompt takes the next line. M3.4 ignores one (`A;k=s`, `k=c`), so a child that marks
  it, as bash with a marked PS2 or §7.2's python bootstrap does, stays `Busy`: the next line is
  queued for a primary prompt that cannot come, and C-c, which loses both lines, is the only way on.
  It is not `Ready`, where C-c would no longer interrupt the child: the model needs a state or a
  field for it. A test: an unfinished input, its continuation prompt, then the line that finishes it
  is sent; and C-c at the continuation prompt interrupts the child.
- Scripted-child tests: blocks delimited correctly across chunk boundaries; a finished block is
  unchanged by a later `clear`, a `reset` and the scrollback's pruning.
- Output is fed in slices that end at each mark, from `Canopy.Session.Frame`'s `cut`, so a block is
  captured before the bytes after its `D`, which may clear the screen, are fed (D51). A `Submission`
  names its block, and says how far its marks put it (`Sent`, `Running`, `Finished`), how many of its
  lines wait for a continuation prompt, and whether any prompt ends it (a blank or interrupted one).
  The model gains `Continuing`. There is no `.Transcript`: the store is the blocks in order, and what
  M3.13 draws from it is the view's.
- `Profile` has its name, `detect`, `command`, `launch` and `recognise`; each other field of §7.1 comes
  with its step. The command alone selects a profile when there is one; `canopy` with no command asks
  the project, which selects none until M3.9's profiles.
- The repeated prompt and the continuation prompt are regressions 119 and 120. Each guard's test fails
  with the guard taken out. Checked by hand on a pseudo-terminal: bash with marked `PS1` and `PS2`, a
  loop typed over three lines. **Done.**

### M3.6 View

- First, in a CR of its own: `Canopy.App.Host`'s screen (the region, the reflow after a resize, a
  failed write) and `Canopy.App.Run`'s input thread are copies of `Tendril.Run`'s, as `validity` is of
  its verdict. One module of tendril's holds each, and `Tendril.Run` and canopy both use it. **Done**:
  `Tendril.Term.Screen` (`draw`, `commit`, `release`, `redraw`, `overdrawn`, `resize`, `hostSize`), given its write and
  size as functions; `Tendril.Term.Tty`'s `listen`; `Tendril.Term.Session`'s `withScreen`; `Tendril.Editor`'s `verdict`; and `defaultSize` and
  `sizeOr` beside `Size`. The copies differed in two places, where canopy's was right: a commit refused
  while the program is stopped, and a new width after a stop (regressions 135 and 136).
- `Canopy.App.View`: `view :: Model -> ChildFrame -> Surface`, ghostty cells → tendril `Doc` with
  palette resolution; the running block's active-area rows in the live region (§8.3).
  **Done**: it returns `Maybe Doc`, tendril's own live region, and a palette colour stays the host's unless the
  child has changed it.
- Capture after every feed, from the watermark, committed with the next frame; a PTY read fed in
  slices that cannot outrun the child's scrollback (§12.2). The slices are M3.5's (`feedNext`), given a
  length as well as a mark to end at. Until then a block longer than the scrollback loses its start.
  **Done** (D53): the capture is committed as the VT it is; what scrolls away before it is known to be output is
  held (§7.3).
- A running block that clears the screen and then writes past the watermark's old row loses the rows
  above it: M3.5 starts again from the top only when the cursor is still before the watermark. The
  capture after each feed must see the clear itself. A test: `clear`, then more rows than were above the
  watermark, in one read.
  **Done**: a slice ends on both sides of an erase, and the watermark goes to where the program starts again.
- The converse: a running block that moves the cursor above the watermark without clearing has earlier
  blocks' rows captured as its own, since M3.5 takes any cursor before the watermark for a clear. Once
  the clear is seen (`Canopy.Session.Frame` could cut at one, and the watermark go to the top there),
  the cursor's place no longer stands for it. To decide: what such a block's content is; proposed, from
  the watermark to the lowest row written. Found by reading, so the test comes first: with finished
  blocks on the screen, `tput cup 5 0; echo x`.
  **Done**, as proposed, but to the last row that holds anything, since the rows written are not known.
- The clear must also reach the prompt rule (§7.3). From a REPL that marks only `A` and `B`, inside a shell
  that has marked its output, a prompt after a clear is at or above the watermark's row, so it is taken for
  the old one, and the child stays `Busy` until C-c. Once the clear is seen, the row no longer says that a
  prompt is old; the same goes for a cursor moved above the input. Tests, with the shell's `C` sent
  first and a second input queued: `ESC[H ESC[J` then `A` and `B`; and `ESC[A ESC[A ESC[J done`, then
  `A` and `B`. Each sends the second input.
  **Done** for a clear (regression 143). A cursor moved up with nothing erased is still taken for a redraw (§7.3).
- A prompt string that contains the `D` mark sends it again when the shell redraws the prompt (§7.3 takes
  any `D` as proof of a new one). A redraw before the shell reads an input, as on a resize, then ends that
  input's block with the last command's status, and sends the next queued input early. Proposed, once the
  clear is seen: ignore a `D` on the watermark's row or above it while the submission is only `Sent`.
  Test: `PS1` of `D;$?`, `A`, `$ `, `B`, redrawn on its row with two inputs queued, sends one.
  **Done**, and only where the last block ended by a prompt (regression 144).
- Frame coalescing (~8 ms) and `RenderHold` suppression (§12.2). **Done**; a hold lasts a second at most.
- Property: a block's `UNWRAP` capture, fed to a fresh terminal, gives back its cells; and a flood
  of newlines loses no row. Resolves §14.2's two capture checks. **Done** (`Test.Canopy.App.Screen`); the first
  found regression 145.
- A throughput spike: 100 MB through the fake REPL, against §12.1's budget, reported in the CR. A
  large miss changes the design here, before the rest of M3 is built on it. **Done**: 16% of raw `cat` as first
  built, a large miss; about 50% after joining a burst's output, a scrollback
  limit in bytes, a drawing thread and three capabilities (D52, §12.3). By `cat` in a
  framed shell, not the fake REPL, which builds its output whole.
- A line that scrolls away in parts is printed with a line break after each, which D53 says it is not. **Done**
  (§7.3, D53, regression 150): `captureScrolled` gives the unfinished line as a piece of its own; `Canopy.App.Interpret`
  holds it back and joins what continues it (`Canopy.Session.Line`), and releases it where a mark or an erase
  moves the watermark, so that `Canopy.App.Host` is given whole lines only. Tests: a line of 40,000 characters
  is one `Printed`, and one line of the host's once it is widened; the same with a style and a link open across
  the cut, and with a wide character at it; whole lines before it are printed without waiting; an erase, a
  document and the child's exit each release it, in order; a line over the cap is broken there only, and
  the loop does not wait for a frame because of what is held. The 100 MB figures (§12.3) are the same for short lines.
- Screen goldens: output while typing; a `\r` progress bar animates in place and is committed once. **Done**, with
  scrolling, a clear, a hold, and rows drawn by a cursor that moves up.
- In a CR of its own: a cell erased with a background keeps where its colour came from. `Cell.background`
  is already RGB, so `Canopy.App.View` looks for a palette entry of that colour, and a true colour that equals
  one is drawn in the user's theme. libghostty says which it is (`GHOSTTY_CELL_DATA_CONTENT_TAG`, then
  `COLOR_PALETTE` or `COLOR_RGB`), so `Cell` should carry a `CellColor`, read only where a background is present
  and the style names none, and the view's `entries` map goes. Tests, as a numbered regression: `ESC[48;2;r;g;bm
  ESC[K` with a palette entry's own RGB stays RGB, `ESC[44m ESC[K` stays entry 4, and so does the second of two
  entries of one colour. The render benchmark's allocation gate holds (§12.3).
  **Done** (regression 155): `Cell.erased`, beside the resolved `background`. A direct colour is the resolved one,
  so only the content tag and the palette's index are read. **M3.6 is done.**

### M3.7 Submission, queueing and input focus

- `SubmitStyle`: `Channel` (one frame on fd 3), `Lines`, `Bracketed` (auto when child set 2004, via
  the paste encoder), `Wrapped`, `BlankLineTerminated`, `Custom` (§7.5).
  **Done**, in `Canopy.Session.Submit`; `Generic` is `Bracketed`. Lines end in `\r`, as §7.5 says, where M3.4 sent `\n`.
- Input queued in `Starting`/`Busy` as type-ahead, shown dimmed. **Done.**
- An input queued behind one of several lines goes out at the prompt after the first line, so its block
  gets a later line's output and status. `Bracketed` should avoid most of it (to be checked: the marks
  bash sends for such an input). For `Lines`, hold the queue while lines are unread, only for a child
  that has marked a continuation prompt, as holding it would hang one that does not; each new primary
  prompt counts off a line, and C-c clears the count. Tests: `a\nb` pasted and `later` queued, each
  status in its own block; and a child with unmarked continuation prompts does not hang.
  **Done** (regression 157), for every child, since the quiet timer ends the wait (D54). Checked: bash, zsh and
  PyREPL take a paste as one submission.
- An input submitted at a primary prompt while the child has pasted lines left to read drops their count
  (regression 130 kept it at a continuation prompt only), so the input's own output can be in no block, and
  C-c may not reach it. Proposed: carry the count into the new submission, apart from the count that
  decides whether a continuation prompt asks for more, since a program that reads the pasted lines itself
  would otherwise hang an unfinished input. Tests: from a child that marks only `A` and `B`, `a\nb` pasted
  and `c` submitted at the prompt after `a`, each output in a block; and pasted lines that `read` or `cat`
  takes, then an unfinished `for`, which gets its next line.
  **Done** (regression 158), once the child has gone quiet; before that the input waits, and gets its own block. C-c
  there interrupts the child (regression 161).
- Inputs typed before bash's first prompt, with Ghostty's integration and a slow prompt (30 ms), have
  each one's output in the next one's block: the second start mark comes a row lower, before any `B` has
  shown that the child sends one (§7.3). To decide: how to tell before the first `B`; proposed, hold the
  second queued input until the first prompt's `B` or the first input's `C` or `D`, without hanging a
  child that sends only `A`. Test: regression 125's transcript, with the inputs queued in `Starting`.
  **Done** (regression 159): what waits is told by the next mark, or by the child going quiet.
- `InputFocus` (§6.4, D26): the quiet timer and its termios read; `ToProgram` on a cursor left
  mid-row, `Masked` when the child cleared `ECHO`; the focus in the prompt and its toggle key;
  masked input kept out of history. **Done**: the key is `C-x o`.
- C-d at a continuation prompt, in zsh: zsh answers it at `for>` with a list of completions and no
  mark, and goes on waiting there, so what is queued behind it waits until C-c (§6.4). To decide: a way out that
  needs no mark; proposed, the quiet timer releases the queue, without undoing regression 133. The same
  answer decides an input entered just after a C-d that was sent at once: the state stays `Continuing`,
  so the input goes out as more of what the C-d ended. Going `Busy` there, as the queue does, closes
  that race but holds the input in zsh, so it waits for the way out. Tests: `if x`, C-d, `later`, from a
  child that answers the C-d with a primary prompt, and from one that prints text and no mark.
  **Done**, as proposed (regressions 160 and 162). zsh with many completions asks whether to list them, and takes the
  released input's first key as the answer.
- Scripted-child tests: a program that reads a line in the middle of a block; a password prompt. **Done**, and on a real
  terminal. Checked by hand over bash with Ghostty's double start marks and a slow prompt, and over zsh. **M3.7 is
  done.**

### M3.8 Echo suppression

- `NoEcho` for `Channel`; `CookedChild` through `SendUnechoed` (clear `ECHO`, set `ECHONL`, write,
  restore); `ChildEditorEchoes` (bytes sent + end-of-input sequence) (§7.4); runtime fallback with
  a one-time notice.
  **Done**, in `Canopy.Session.Echo` (D55). `Generic` is `ChildEditorEchoes`, for a cooked child as well. The echo is
  compared as the terminal's text; a profile that knows its editor's end-of-input sequence gives that instead.
  `ECHONL` is not needed: the echo is back before a line's end is written.
- The end of a submission's echo lets the next `A` count as a new prompt, for every child: this
  replaces M3.4's rule where M3.5 kept it, a child that sends only `A` and `B` and an empty line.
  **Done** (regression 175). A later line of an input of several gets its block at its echo, named by the line.
- A `CookedChild` submission with a line over 4095 bytes is refused with a notice; a test shows the
  line discipline cutting one that is sent anyway (§7.4). **Done.**
- Resolves §14.2's open check on changing the echo from the master around the write. M3.3 saw
  the restore beat the line discipline under load, so the write must wait until the text is read
  before the echo is put back, or the echo must stay off by another means.
  **Done** (regression 176): a poll of the slave waits for the line discipline (§14.2).
- For M3.9: ghci's prompt in §7.2 marks its end before its text, so its profile gives the sequence
  (`ESC [?1l ESC >`, checked with 9.12.4), or marks the end after the text, where the text alone is enough.
  No built-in profile is `CookedChild` or `NoEcho` yet.
- Checked by hand over bash, zsh, ghci and `code.interact`, each with marks in its prompt only, with queued,
  blank and pasted inputs (regressions 177 and 178). **M3.8 is done.**

### M3.9 Setup, python and ghci profiles

- Typed `SetupStep`s run in `Starting`, hidden startup block shown on failure; refused inputs
  (`:set prompt`) (§7.2).
  **Done** (D56): one `Setup`, lines and a limit, in place of steps, typed once the child is quiet in its own line
  editor. Its banner and load errors are still printed. `launch` may decline a command that starts no REPL.
- `Canopy.Profile.Builtin.Python`: a bootstrap that reads its submissions from fd 3, sends `C` and
  `D;<status>` itself, and discards unread terminal input at each prompt. Resolves §14.2's check on
  it.
  **Done.** It is a loop of its own, not `code.interact`, which takes one statement at a time.
- `Canopy.Profile.Builtin.Ghci`.
  **Done**, for `ghci`, `cabal repl`, `stack ghci` and `ghc --interactive`. Its prompts mark their end after the text,
  so the echo is found by text.
- C-d at the prompt of a child that submits on a side channel: M3.7 sends it to the terminal, which such a child
  does not read there. To decide: close the channel, or have the bootstrap end on it.
  **Done**: the channel is closed (`EndSubmissions`), after the submissions before it.
- `Test.Canopy.Profile.Repls` runs both against the real REPLs, which building this repository needs anyway. Checked by
  hand with python 3.12 to 3.14, ghci, and `canopy` alone in a cabal project.
- Left for later: canopy's own `> ` is still drawn for the child's prompt text (§7.2), which M3.14's profiles may set;
  `refuse` is a function, and a TOML profile's (M3.14) will be made from M3.10's patterns. **M3.9 is done.**

### M3.10 Regex and sentinel framing

- `PromptRegex` matched on child-terminal rows; `Sentinel` (§7.3).
- **Answer D-deferred-10**, so that canopy has one regex engine: compile every `#match?` pattern in
  Helix's and nvim-treesitter's queries for the built-in languages with each candidate (the patterns
  need no grammar), and record the choice in DESIGN.md §15. M4.9 confirms it.
- Exact-block features unavailable for `PromptRegex` profiles by type (§14.4).

### M3.11 Interrupts, exit, resize

- C-d as C-c is: a `Child` operation that the child's writer resolves to the terminal's `VEOF` as it
  writes, in order after earlier sends. It replaces `sendEnd`'s guess of `^D` for a child that has not
  reported its settings (M3.4).
- Ctrl-C → `Interrupt` when busy (M3.3) / clear input when editing; Ctrl-D → `VEOF` on empty input (§6.2).
- `Exited` with restart offered, transcript kept. Host resize propagated to child and child terminal.
- Decide whether a child's exit closes its terminal: a background process holding the slave
  delays the hang-up, and with it M3.3's `Ended`. A restart or a stop needs an operation that
  closes a child (M3.3 left `Signal` out). `Interrupt` echoes no `^C`: decide whether to show one.

### M3.12 Passthrough

- `Paging Alternate`: host alternate screen, child render state mirrored, host input decoded by
  tendril and re-encoded by libghostty from the child's modes; escape chord (§8.6).
- The host's modes follow the child's while it pages (mouse tracking, focus, bracketed paste, kitty
  keyboard flags, cursor style and visibility), and are restored on leaving.
- `Paging Primary` (D31): raw mode on the primary screen passes input through and keeps the inline
  display; it starts only after the quiet timer. Test: haskeline going raw before its prompt does
  not start it.
  It replaces the masked focus that M3.7 gives any program with its echo off, but a raw password prompt (sudo's
  `pwfeedback`) must stay masked where canopy draws what is typed.
- Paste into a full-screen child through the safety check; `Rejected` asks (§8.5).

### M3.13 Transcript view

- The store's blocks replayed into a second libghostty terminal and drawn on the host's alternate
  screen, over M3.12's machinery (§8.4, D24): scrolling, and a return to the inline prompt that
  leaves the host's scrollback as it was. Output that arrives meanwhile is captured, and committed
  on return.
- Screen goldens: a session's blocks in the view are what was committed, at the width they ran at
  and at a narrower one.

### M3.14 User profiles in TOML

- `Canopy.Config.Codec`: `toml-parser` codec to `Profile`, applicative validation reporting every
  error with locations; `extends` via `Profile Partial` (§7.1, §10.5).

### M3.15 Benchmarks and e2e harness

- Keystroke-to-frame and child-throughput benchmarks against §12.1's budgets: each met, or its miss
  recorded there with its cause.
- `canopy-e2e` with the host side attached to a headless libghostty terminal (§11.5); nightly
  workflow with pinned ghci and python. Scenarios: output while typing, progress bar, `help()` pager,
  Ctrl-C. **M3 exit.**
- Resolves §14.2's musl spawn check, if a musl job is added here; otherwise it stays open.

---

## M4 — tree-sitter

Exit: §5B.7 passes; built-in profiles' grammars bind and their queries compile under `Strict`;
highlighting, completeness and indentation goldens for the built-in profiles (§13).

### M4.1 `tree-sitter-ffi` complete

- `TreeSitter.FFI.Api` (every scalar/pointer function, `safe`/`unsafe` per §5A.3 on each import),
  `TreeSitter.FFI.Types` (all structs and enums), shims complete.
- Vendored `tree-sitter-json` at a pinned tag in the test suite (§5B.7).
- Tests: struct sizes vs `sizeof`; each shim against the direct C call (a C test helper calls both).
- A signature check like `check-ghostty-signatures.py` (§3.3, §5A.2): `capi` does not catch integer
  widths or pointers to Haskell types.

### M4.2 Budget, input reader, dynamic language

- `tsffi_budget_progress` / `TsffiBudget`, `tsffi_buffer_read`, `TreeSitter.FFI.Budget`,
  `TreeSitter.FFI.Language` (`capi "dynamic"`) (§5A.3, §5A.4).
- Tests: deadline and cancel word stop a parse.

### M4.3 Trees, nodes, pure reads

- `Tree g`, `Node g` (ForeignPtr-kept), `TreeSitter.Internal.Pure` with its purity argument in the
  header (§5B.2); every node read and `toSExpr`; `nodeText`.
- Reads that hold C memory use `unsafePerformIO` under `bracket`, the others
  `unsafeDupablePerformIO` (D29). Nominal roles on `Language`, `Tree` and `Node` (D30).
- Unsafety-audit `grep` updated (§10.6).

### M4.4 Parse effect

- `Parse` effect, `runParse` with owner-thread check, `runParseIsolated`, `Budget`/`CancelToken`,
  `Aborted` (§5B.3).

### M4.5 Edits and incremental parsing

- `EditedTree` carrying its edited source, `edit` (copy-then-edit) over `splice`s, `parse` from a
  `Source`, `changedRanges` (§5B.2, §5B.3, D29).
- Properties: incremental equals fresh; persistence; `edit`'s points agree with naive ones, and its
  text is the old one with the splices applied (§5B.7).

### M4.6 Concurrency stress test

- Reads of one `Tree` from every capability under `-threaded +RTS -N` while another thread edits
  copies, checked against a single-threaded baseline, with every cursor made freed (§5B.7). Backs
  §14.2's purity row.

### M4.7 Grammars

- `loadGrammar` (dlopen, ABI range, `LoadError`, a fresh `'Dynamic d` for each load, D29),
  `deriveGrammar` TH with `addDependentFile`,
  `bindGrammar`, `kindOf`, `fieldOf` (§5B.4).
- Tests on json; `bindGrammar` fails with the right names on a modified `node-types.json`.

### M4.8 Queries

- `Query g c`, `Capture`, `compileQuery`, `QueryError` with line/column; pure `matches`/`captures`
  that take no deadline and return `Found`, with `matchesWithin`/`capturesWithin` in `Parse` for a
  budget (§5B.5, D29).

### M4.9 Predicates

- All listed predicates and directives, decoded at compile time; `PredicatePolicy`.
- **Confirm D-deferred-10's answer** (M3.10) by running Helix's and nvim-treesitter's queries for
  the built-in languages and counting mismatches; record in DESIGN.md §15.
- That needs the built-in grammars, so this step adds `canopy/grammars/pins.toml`,
  `scripts/build-grammars.sh` and CI's cached grammar build (§2.8 step 1). They are data and a
  script, so the binding half still needs nothing of canopy's code.
- Nightly cross-check against the `tree-sitter query` CLI where installed.

### M4.10 Highlighter and benchmark

- `TreeSitter.Highlight` with injections (cached per site) and locals (§5B.6).
- Benchmark: incremental reparse + highlight of a one-character edit (§12.3).

### M4.11 Grammar pins and `canopy grammar`

- Over M4.9's `pins.toml`: committed `node-types.json` per built-in grammar,
  `Canopy.Syntax.Grammars` splices; `canopy grammar fetch|build` (§9.1), which also installs the
  grammar repository's own queries (D27). `Canopy.Child.Process` for the build (§6.3).

### M4.12 Grammar store

- `Canopy.Syntax.GrammarStore`: Helix layout, `; inherits:`, compile every query at startup with
  line/column errors.
- Built-in queries: each grammar repository's own highlights, injections and locals, and canopy's
  indents and text objects (`canopy/queries/<lang>/`, D27).
- Test: every built-in profile's grammar binds and its queries compile under `Strict`.
- Resolves §14.2's Helix-query-collection check.

### M4.13 Edit adapter and the tree in the model

- `Canopy.Syntax.Edit` (tendril edits → `splice`s); property across the adapter (§11.3).
- Current input's `Tree` in `Model`, parse as a `Command` with a few-ms budget, idle retry on `Aborted`.

### M4.14 Highlighting

- `Canopy.Syntax.Highlight`: closed `HighlightCapture`, total theme table incl. Helix capture names,
  over `changedRanges`; plugged in as `Plugins.highlight` (§5.5).
- Themes: a TOML table from capture names to styles, decoded at startup, with a built-in default
  (§9.1).

### M4.15 Completeness

- `Canopy.Syntax.Complete` as `Plugins.validate`, `NotReady` while the tree is behind the buffer
  (§5.5, §9.1): ERROR/MISSING at end, unclosed brackets; profile rules
  (`:{`, trailing `\`).

### M4.16 Indent and structure

- `Canopy.Syntax.Indent` (`indents.scm`, closed `IndentCapture`), `Canopy.Syntax.Structure` (expand/
  shrink selection, bracket matching, auto-pairs), plugged in as `Plugins.enclosing`.
- Goldens for the built-in profiles: highlighting, completeness and indentation. **M4 exit.**

---

## M5 — LSP

Exit: scripted-LSP session tests; nightly e2e with pyright/basedpyright and HLS.

### M5.1 Transport

- First, a probe (§14.2): does HLS type-check a file that is in no component against the project's
  packages? Its answer may change §9.2 before M5.3 and M5.6 are built on it.
- `Canopy.Lsp.Transport`: `Content-Length` JSON-RPC over stdio, as an effect with a scripted
  interpreter (expected requests, canned responses, fail on unexpected) (§11.4).

### M5.2 Client and capabilities

- `Canopy.Lsp.Client`: `SMethod`-indexed requests that return a `RequestId`, their responses
  arriving as events (§10.3, D25); initialize/shutdown, `$/cancelRequest` on superseded revisions. `Canopy.Lsp.Capabilities`: `Supports m` tokens, for one
  server session, with no dynamic registration declared (§10.3).
- `Canopy.Lsp.Rows` if any `row-types` field is touched.

### M5.3 Source maps and projections

- `SourceMap from to` (§10.2), `Shadow`, `Projection`; Generic and Python projections (python's of
  the inputs that compiled).
- Properties: source maps round-trip where they map. Goldens for python shadow documents.

### M5.4 Shadow document lifecycle

- Server spawn per profile (`Canopy.Child.Process`), `didOpen`/`didChange`, on-disk `.canopy/session-<id>.<ext>` and generated
  `.gitignore` when the profile requires it; server crash → disabled with notice, restart offered.

### M5.5 REPL introspection

- `Introspection` hidden queries when `Ready`, purity declared, cache per (query, transcript length)
  (§9.3); ghci and python.
- `Querying` (§6.4, D32): a submission made while a query is out waits for it. Test: python's `_`
  is unchanged by a query.

### M5.6 ghci projection

- Tree-sitter classification (imports hoisted, declarations renamed on shadowing, `canopy_it_N`,
  `x <- e` with type from `:type`); per-construct goldens (§9.2, §14.5).

### M5.7 Diagnostics

- Diagnostics mapped through the source map, earlier blocks' dropped, shown under the input; session
  toggle (§14.5).

### M5.8 Completion merge

- `Canopy.Intel` merge of LSP and REPL candidates and ranking (§9.4); answering tendril's completion
  request (§5.5), with kinds/types and docs side panel.

### M5.9 Hover, type bar, signature help

- LSP `hover` with REPL fallback; live type of expression under cursor; `signatureHelp` (§8.2).

### M5.10 Semantic tokens

- `semanticTokens` overlay on tree-sitter spans when revisions match (§9.1).

### M5.11 Session tests and nightly e2e

- Whole scripted sessions (late completion with an old revision dropped, etc.); nightly e2e with
  basedpyright and HLS at pinned versions. **M5 exit.**

---

## M6 — depth

Exit: feature table §8 complete. Steps are mostly independent of each other. M6.13 and M6.14 are
lists: each feature in them is a CR of its own.

### M6.1 Vi keymap

- `Tendril.Keymap.Vi`, `ViNormal`/`ViInsert` commands, cursor shape per mode; tree-sitter text
  objects (`textobjects.scm`) from canopy.
- Answers D-deferred-14: whether `k` and `j` in normal mode recall history at the first and last
  line, as `Move LineUp` and `Move LineDown` do in the editor now, or a keymap binds that.

### M6.2 Helix keymap and user keybindings

- `Tendril.Keymap.Helix`; user keybinding files decoded at startup with all mode errors at once (§5.4).

### M6.3 History database

- In a burst of keys the loop asks for a hint per key, all but the last stale. With a history worth
  scanning, only the newest is asked, as `Tendril.Run` does.
- SQLite history, answering tendril's history requests (§5.5), with context per entry; prefix up-arrow per profile; Ctrl-R fuzzy
  popup ranked by recency/project/success (§8.8).

### M6.4 History browser

- Prompt-less list, multi-select and insert (§8.8).

### M6.5 Blocks

- The terminal's `SELECTION` data key and option, as `TerminalData`/`TerminalOption` constructors
  over the selection API's value (left out of M1.5).
- In the transcript view (M3.13): Alt-↑/↓ selection, copy input/output/both, re-insert and re-run,
  expanding a fold. Inline: output committed folded with "N more lines", timing and exit/exception
  markers (§8.3, §8.4).
- Result references (`_3`) where the profile's introspection provides them (§8.4).

### M6.6 Search

- `Ghostty.Effectful.Search` (FFI + effectful) and transcript search including folded output, over
  the transcript view's terminal (M3.13, §8.4).
- At libghostty-vt 1.0 the search's selection moves with `ghostty_search_select_next`/`_prev` (the
  `OPT_SELECT_NEXT`/`PREV` options are gone), and its data and option keys start at `INVALID = 0`.

### M6.7 Export

- Script / plain / HTML export from the store, through the formatter (§8.4).

### M6.8 Rewind and checkpoints

- Profile purity marks; rewind *k* blocks by restart + replay, asking before impure ones; named
  checkpoints (§8.4, §8.7).

### M6.9 Sessions

- The block store as a journal on disk; `--continue` commits its blocks again and replays their
  inputs (§8.7, D23).

### M6.10 Snapshots (optional)

- Optional since D23: the journal restores a session's display (M6.9), and §8's audit (M6.17) does
  not need this step. Build it only if the child terminal's exact state proves to be wanted.
- `Ghostty.Effectful.Snapshot` (FFI + effectful); exact screen restore without re-running.
- The snapshot byte format is outside libghostty-vt's 1.x ABI promise, so a stored snapshot must be
  allowed to fail to decode after an upgrade: the session falls back to replay (DESIGN.md §8.7).
  `snapshot.h`'s two by-value functions get shims then.

### M6.11 Paste-transcript cleaning

- `pastePrompts` stripping, output lines dropped, original one undo away (§8.5).

### M6.12 Input modes

- `InputMode`s with trigger, prompt, grammar, per-mode history and submission transform; generic `;`
  shell and `:canopy` modes (§8.9).

### M6.13 Editor conveniences and LSP actions

- `EditExternal` (`$EDITOR`, evaluate on save), history ghost suggestions accepted with →,
  format-before-submit, code actions mapped back through the source map, go-to-definition in
  `$EDITOR`, `?`/`??` help and source keys (§8.1, §8.2).

### M6.14 ghcitty parity for ghci

- `:core`/`:stg` out of process, Hoogle, typed-hole completion, binding explorer, `Canopy.Watch`
  auto-reload as a block (§8.2, §8.4).

### M6.15 Rich output

- The `KITTY_GRAPHICS` data key (a borrowed handle, left out of M1.5).
- Kitty graphics placements (render-state FFI, `kitty_graphics.h`, and `sys.h`'s PNG decoder hook;
  passthrough when the host supports it), OSC 8
  hyperlinks end to end, opt-in output-as-code highlighting per profile (§8.3).
- At libghostty-vt 1.0: the placement iterator's `LAYER` option is a bitmask of the
  `GHOSTTY_IMAGE_LAYER_MASK_*` bits (`Ghostty.FFI.Types`, 0 for no filter); the image data keys are
  `GHOSTTY_KITTY_GRAPHICS_IMAGE_DATA_*`, with `PIXELS`/`EXPECTED_LEN` for `DATA_PTR`/`DATA_LEN`;
  `sys.h`'s options start at `INVALID = 0`; the oldest image is evicted by transmission.
- Consider binding `GRAPHEMES_BUF` (into the already bound `GhosttyCodepointBuffer`) if M2's width
  oracle wants codepoints without a UTF-8 round trip.

### M6.16 Node, Julia, utop and shell profiles

- `Canopy.Profile.Builtin.Node`, `.Julia`, `.Utop`; resolves §14.2's node and julia setup checks.
- Node and julia join the nightly e2e (§11.1).
- Proposed: `Canopy.Profile.Builtin.Bash` and `.Zsh`, whose bootstrap ends the prompt with `B` where the shell's
  own integration sends none, as kitty's does not. A job's short output at an idle prompt is then shown, where
  §7.3 (regression 152) cannot tell it from the prompt, and so is any before the first input; the other limits
  §7.3 lists for a child that sends no `B` go with it. Not a quiet timer instead: a prompt that draws itself
  again later (a clock, an asynchronous git status) would be printed as output each time. To check: `B` is
  added after the user's configuration and after hooks that set the prompt anew each time; it takes no width
  (`\[ \]`, `%{ %}`); and a prompt that has one gets no second. A shell started inside another program is not
  reached. Tests: with kitty's integration, `(sleep 1; echo hi) &` at an idle prompt shows `hi`, and does so
  before any other input; a prompt set by a hook has one `B`.

### M6.17 §8 audit

- Walk every row of §8's tables, link each to its test, fix gaps. **M6 exit.**

---

## M7 — tooling

Exit: a client library test drives a session; the release job's static binary passes the version
check.

### M7.1 Serve mode

- `Canopy.Serve`: JSON-RPC on a socket — submit inputs, read structured blocks, subscribe to events
  (§8.7).

### M7.2 Client library and test

- A small client library and a test that drives a full session through it against the fake REPL.

### M7.3 Release build

- A release workflow: `build-libghostty.sh --release` (baseline CPU, D17), the `static` flag on
  (D11), and a `canopy` binary with no runtime library dependency, which runs the version check
  (§3.4) and the fake-REPL session before it is published. **M7 exit.**
