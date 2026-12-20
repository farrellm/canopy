#!/usr/bin/env python3
"""No catch-all alternative in the state machine (DESIGN.md §10.4).

`Event` and `Command` are closed sums handled by total functions, so that a
new constructor is a compile error wherever it is not handled. A wildcard
alternative (`_ -> …`) or a bare variable one (`other -> …`) would handle it
silently, so neither may appear in `Canopy.App.Update`. hlint cannot say
this (its rules match expressions of a fixed shape, not "any alternative of
any case"), so this is a check of its own, by lines, with fixtures:
everything under lint/fixtures/wildcard/reported must be reported, nothing
under lint/fixtures/wildcard/allowed. Run from the repository root.

A lambda's argument (`\\_ ->`) is not an alternative and is allowed; so are
wildcards inside a pattern (`Just _ ->`, `Busy _ _ ->`).
"""

from __future__ import annotations

import re
import sys
from pathlib import Path

CHECKED = [Path("canopy/src/Canopy/App/Update.hs")]
FIXTURES = Path("lint/fixtures/wildcard")

# An alternative whose whole pattern is `_` or a variable, guarded or not:
# at the start of a line, or after `of`, `\case` or a `;` or `{` of an
# explicit layout.
ALTERNATIVE = re.compile(
    r"(?:^\s*|\bof\s+|\\case\s+|[;{]\s*)(_|[a-z][A-Za-z0-9_']*)\s*(?:\|[^>]*)?->"
)
# A type signature's continuation line (`  a ->`) is not an alternative.
# A pattern alone on its line: `_`, or a variable.
LONE_PATTERN = re.compile(r"^\s*(_|[a-z][A-Za-z0-9_']*)\s*$")
# An `=` that binds, not one of `=>`, `==`, `>=`, `<=`, `/=`.
BINDING = re.compile(r"(?<![=<>/:])=(?![=>])")
KEYWORDS = {"forall", "if", "then", "else", "let", "in", "do", "where", "case", "of"}


def catch_alls(path: Path) -> list[tuple[int, str]]:
    found = []
    in_signature = False
    lines = path.read_text().splitlines()
    for n, line in enumerate(lines, 1):
        code = line.split("--", 1)[0]
        stripped = code.strip()
        if not stripped:
            continue
        # A top-level signature runs from `name ::` until a line that does not
        # continue it (indented lines after it are its arguments).
        if re.match(r"^[a-z][A-Za-z0-9_']*\s*::", code):
            in_signature = True
            continue
        if in_signature:
            if code[:1].isspace() and not BINDING.search(code):
                continue
            in_signature = False
        for m in ALTERNATIVE.finditer(code):
            if m.group(1) not in KEYWORDS:
                found.append((n, line.rstrip()))
        # ormolu puts a guarded alternative's guards on the lines after its
        # pattern, so a pattern alone on its line, before a guard, is one too.
        if LONE_PATTERN.match(code) and stripped not in KEYWORDS:
            after = next((l.strip() for l in lines[n:] if l.split("--", 1)[0].strip()), "")
            if after.startswith("|"):
                found.append((n, line.rstrip()))
    return found


def main() -> int:
    status = 0
    for path in CHECKED:
        for n, line in catch_alls(path):
            print(f"FAIL    {path}:{n}: catch-all alternative: {line.strip()}")
            status = 1
    for path in sorted((FIXTURES / "reported").glob("*.hs")):
        if catch_alls(path):
            print(f"ok      reported: {path}")
        else:
            print(f"FAIL    not reported: {path}")
            status = 1
    for path in sorted((FIXTURES / "allowed").glob("*.hs")):
        hits = catch_alls(path)
        if hits:
            print(f"FAIL    reported: {path}:{hits[0][0]}")
            status = 1
        else:
            print(f"ok      allowed: {path}")
    if status == 0:
        print(f"ok      no catch-all alternative in {', '.join(map(str, CHECKED))}")
    return status


if __name__ == "__main__":
    sys.exit(main())
