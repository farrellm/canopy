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
