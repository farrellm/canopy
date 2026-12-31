#!/usr/bin/env python3
"""No catch-all alternative in the state machine (DESIGN.md §10.4).

`Event` and `Command` are closed sums handled by total functions, so that a
new constructor is a compile error wherever it is not handled. A wildcard
alternative (`_ -> …`), a variable one (`other -> …`), or any other whose
pattern has no constructor or literal (`(_, _) -> …`), would handle it
silently, and so would a function's last equation (`f _ = …`), so none may
appear in `Canopy.App.Update`. hlint cannot say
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

# An alternative's pattern, up to its arrow or its guards: at the start of a
# line, or after `of`, `\case`, `\cases` or a `;` or `{` of an explicit
# layout. A lambda's argument has a `\` before it, so it is none.
ALTERNATIVE = re.compile(
    r"(?:^\s*|\bof\s+|\\cases?\s+|[;{]\s*)([^\s|;{}\\=<>-][^|;{}\\=<>-]*?)\s*(?:\|[^>]*)?->"
)
# A function's equation: its indentation, its name and its arguments.
EQUATION = re.compile(r"^(\s*)([a-z][A-Za-z0-9_']*)\s+([^\s|=<>:\\][^|=<>\\]*?)\s*(?:\||=(?![=>])|$)")
VARIABLE = re.compile(r"(?<![A-Za-z0-9_'])[a-z_][A-Za-z0-9_']*")
# An `=` that binds, not one of `=>`, `==`, `>=`, `<=`, `/=`.
BINDING = re.compile(r"(?<![=<>/:])=(?![=>])")
KEYWORDS = {"forall", "if", "then", "else", "let", "in", "do", "where", "case", "of"}


def matches_anything(pattern: str) -> bool:
    """Whether a pattern has variables and wildcards but no constructor or
    literal, however it is spelt: `_`, `other`, `x@_`, `!x`, `(_, _)`."""
    names = VARIABLE.findall(pattern)
    rest = VARIABLE.sub("", pattern)
    return bool(names) and KEYWORDS.isdisjoint(names) and not re.search(r"[A-Z0-9\"'\[:]", rest)


def catch_alls(path: Path) -> list[tuple[int, str]]:
    found = []
    # The function each indentation's last equation is of.
    equations: dict[int, str] = {}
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
        caught = any(matches_anything(m.group(1)) for m in ALTERNATIVE.finditer(code))
        # ormolu puts a guarded alternative's guards on the lines after its
        # pattern, so a pattern alone on its line, before a guard, is one too.
        # A variable applied to something there is a function's equation, and a
        # line that starts with a guard has no pattern.
        if not stripped.startswith("|") and matches_anything(stripped) and not re.match(r"[a-z][A-Za-z0-9_']*\s+\S", stripped):
            after = next((l.strip() for l in lines[n:] if l.split("--", 1)[0].strip()), "")
            caught = caught or after.startswith("|")
        # A second equation of one function that takes anything catches what
        # the ones before it do not.
        indent = len(code) - len(code.lstrip())
        equations = {i: f for i, f in equations.items() if i <= indent}
        if (m := EQUATION.match(code)) and m.group(2) not in KEYWORDS:
            caught = caught or (equations.get(indent) == m.group(2) and matches_anything(m.group(3)))
            equations[indent] = m.group(2)
        if caught:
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
