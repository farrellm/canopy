# canopy

The application (`DESIGN.md` §6–§9): the library `Canopy.*`, the `canopy` executable, `canopy-test`,
and `canopy-e2e`, which runs nightly against real REPLs and is empty until M3. The pure core
(`Canopy.App.{Model,Update,Event,Command,View}`) may not import the IO subsystems (§2.6 rule 4), and
of `Ghostty.Effectful.**` it sees only the plain-value modules (rule 2, D25). `canopy` still prints each component's version, M0's check that every package edge is wired. The
C0 vocabulary is in: `Canopy.Units` (spaces and positions) and `Canopy.Optics`, whose state
operators take the state's type first, `use @Model #count` (D48).
