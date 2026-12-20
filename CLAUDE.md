# canopy

A language-agnostic REPL frontend for the terminal: a terminal emulator (libghostty-vt) with one pane,
a line editor, tree-sitter and LSP. **M0 (infrastructure), M1 (the ghostty bindings) and M2 (tendril, with
`tendril-demo`) are built; M3 (canopy itself) is under way (M3.1–M3.4)** (`PLAN.md`). [`DESIGN.md`](./DESIGN.md) is the architecture and is ahead of the code. Where the
two disagree, the design is the intent and the code is behind. Conventions are cassini's
(`../cassini`) on purpose (§2, D10).

| Package | What it is |
| :--- | :--- |
| [`canopy-prelude/`](./canopy-prelude/CLAUDE.md) | `Canopy.Prelude`: relude minus the effectful collisions (§2.3). |
| [`ghostty-vt-ffi/`](./ghostty-vt-ffi/CLAUDE.md) | `Ghostty.FFI.*`: raw capi bindings to libghostty-vt, and the pin (§3). |
| [`ghostty-effectful/`](./ghostty-effectful/CLAUDE.md) | `Ghostty.Effectful.*`: the safe effectful interface (§4). |
| [`tendril/`](./tendril/CLAUDE.md) | `Tendril.*`: the line editor, and `tendril-demo` (§5). |
| [`tree-sitter-ffi/`](./tree-sitter-ffi/CLAUDE.md) | `TreeSitter.FFI.*`: the vendored runtime and the generated shims (§5A). |
| [`tree-sitter-effectful/`](./tree-sitter-effectful/CLAUDE.md) | `TreeSitter.*`: persistent trees, pure reads, typed kinds (§5B). |
| [`canopy/`](./canopy/CLAUDE.md) | `Canopy.*`: the application, its executable and suites (§6–§9). |

| Path | What it is |
| :--- | :--- |
| `cabal.project` | Lists the seven packages. |
| `.ormolu` | ormolu's fixities and re-exports (§2.5). Copied from cassini. Not style config. |
| `.hlint.yaml`, `lint/` | §2.6's layering rules, their fixtures, and `lint/check-layering.sh`; `lint/check-wildcards.py`, no catch-all alternative in `Canopy.App.Update` (§10.4). |
| `scripts/` | `build-libghostty.sh`, `vendor-tree-sitter.sh`, `gen-ts-shims.py`, `gen-unicode-tables.py`, `gen-ghostty-ffi.py`, `check-ghostty-coverage.py`, `check-ghostty-signatures.py`, `check-ghostty-safety.py`, `check-common-stanzas.sh`, `check-haddock.py`, `check-layout-rows.py`, `check-allocation.py`. |
| `_deps/` | Gitignored output of `build-libghostty.sh` (the Zig, the release tarballs unpacked, and the built library) and of `gen-unicode-tables.py` (the pinned UCD files). |
| `.github/workflows/ci.yml` | CI, §2.8 steps 1–8. |
| `.github/renovate.json` | Renovate, for the workflow's actions only (§2.8, D22). |

## Rules

1. **A decision that changes changes `DESIGN.md` in the same commit** (§2.9). D-numbers and section
   numbers are cited from elsewhere, so keep them stable. A deferred decision whose trigger fires
   gets an answer, not a deletion.
2. **House style is §2.3–§2.7, so it is not re-litigated.** In short:
   - relude through the `canopy-prelude` mixins
   - `effectful`, never mtl
   - `optics`, never `lens`: record dot to read, labels to update (a package without `optics`,
     which is every one but `canopy`, uses record-update syntax)
   - explicit export lists
   - no partial functions
   - Haddock on every export, with a 100% floor
3. **The common stanzas are copied into every `.cabal`.** Change all seven together, and
   `scripts/check-common-stanzas.sh` checks that they agree. The project-wide extensions are exactly
   `OverloadedRecordDot`, `OverloadedStrings` and `OverloadedLabels`. Anything else, including
   `BlockArguments`, is declared per module or not used, and M0 writes `f $ do`.
4. **Layering is a lint rule, by module name, across packages** (§2.6). `Main` is trusted with
   nothing, because `tendril-demo`'s `Main` and `canopy`'s have the same name. The one exception is
   rule 8: `Main` may import any of tendril's layers, as any consumer may (D47). So a test suite's
   tests live in `Test.*` modules, not in its `Main`. A rule change comes with fixtures in
   `lint/fixtures/{reported,allowed}`.
5. **Ormolu reads `default-extensions` from each package's `.cabal`. Never pass `--no-cabal`.**
6. **Pins move only on purpose.** `ghostty-vt-ffi/LIBGHOSTTY_VT_VERSION` (with the tarballs' sums in
   `build-libghostty.sh`) and
   `tree-sitter-ffi/TREE_SITTER_VERSION` each change in one commit that says why. A tree-sitter bump
   also regenerates the shims, and a ghostty bump the generated binding (`gen-ghostty-ffi.py`). The
   UCD version and sums in `scripts/gen-unicode-tables.py` are libghostty-vt's Unicode (§5.3): a
   ghostty bump that moves its Unicode moves them, and regenerates tendril's tables, in that commit.
7. **Goldens are read before they are accepted.** Every fixed bug adds a numbered regression case
   and a `CHANGELOG.md` line in the same commit (§11.1).

## Toolchain and commands

GHC 9.12.4, cabal 3.16.1.0, ormolu 0.8.0.2, hlint 3.10 and doctest 0.25.0, as in cassini. Zig
0.17.x, as libghostty-vt 1.0 requires, is needed only to build libghostty-vt, and the script fetches
it. Everything runs from the
root:

- Library: `eval "$(scripts/build-libghostty.sh)"`, once per shell. It sets `PKG_CONFIG_PATH` and
  `LD_LIBRARY_PATH`. Without it, any package that depends on `ghostty-vt-ffi` fails at configure
  time. That is by design (§3.1).
- Build: `cabal build all --enable-tests --enable-benchmarks --ghc-options=-Werror`
- Test: `cabal test all`, `python3 scripts/gen-ts-shims.py --check`,
  `python3 scripts/gen-unicode-tables.py --check`,
  `python3 scripts/gen-ghostty-ffi.py --check`, `python3 scripts/check-ghostty-coverage.py`,
  `python3 scripts/check-ghostty-signatures.py` and `python3 scripts/check-ghostty-safety.py`
- Doctest: `cabal repl --with-repl=doctest --repl-options=-Wno-missing-export-lists lib:<pkg>`, for
  `tendril`, `ghostty-effectful` and `tree-sitter-effectful`
- Lint: `hlint --ignore-glob='lint/fixtures/**' .`, `lint/check-layering.sh`, `python3 lint/check-wildcards.py`,
  `scripts/check-common-stanzas.sh` and `python3 scripts/check-layout-rows.py`
- Format: `ormolu --mode check $(git ls-files '*.hs')`
- Haddock: `cabal haddock all 2>&1 | python3 scripts/check-haddock.py`
- Benchmarks (§12.3): `cabal bench <pkg>-bench <CI's flags> --benchmark-options="--hide-progress --csv out.csv"`,
  then `python3 scripts/check-allocation.py --slack 4096 <pkg>/bench/baseline/ghc-9.12.4.csv out.csv`,
  for `ghostty-effectful` and `tendril`, and for `canopy` with `--only All.canopy.Child` (its
  `Throughput` group is reported, not gated). Name the suite: the root is no package's directory. A baseline is regenerated only on purpose,
  in a commit that says why.
