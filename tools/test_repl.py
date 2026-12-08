#!/usr/bin/env python3
"""Scripted sessions for tools/repl.py (PRODUCTION_PLAN 6e).

Each session is fed to the REPL on stdin (non-TTY: no prompts) and its
stdout is compared line by line with the expected transcript. A line
ending in `...` only has to match as a prefix.

    python3 tools/test_repl.py
"""
import os
import subprocess
import sys
import tempfile

REPO = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
REPL = os.path.join(REPO, "tools", "repl.py")

LIB = """\
fun triple(x: int): int = 3 * x
val base = [| 100 |]
"""

# (name, extra argv, stdin, expected stdout lines)
SESSIONS = [
    ("values", [], """\
1 + 2
(0 - 7) / 2
3 < 4
1.5 +. 2.25
()
[1; 2; 3]
(1, true)
""", [
        "- : int = 3",
        "- : int = -4",
        "- : bool = true",
        "- : float = 3.75",
        "- : int list = <not shown: heap value>",
        "- : (int * bool) = <not shown: heap value>",
    ]),
    ("definitions", [], """\
fun sq(x: int): int =
  x * x
sq(7)
val k = [| 5; 6 |]
sq(k[0]) + k[1]
type shape = Point
  | Circle of int
match Circle(3) with
| Point -> 0
| Circle(r) -> r * 10
fun sq(x: int): int = x * x * x
sq(2)
:type sq(2) > 1
:type (1, sq(2))
:defs
""", [
        "defined fun sq",
        "- : int = 49",
        "defined val k",
        "- : int = 31",
        "defined type shape",
        "- : int = 30",
        "defined fun sq",              # replaces the first sq in place
        "- : int = 8",
        "- : bool",
        "- : (int * int)",
        "fun sq(x: int): int = x * x * x",
        "val k = [| 5; 6 |]",
        "type shape = Point",
        "  | Circle of int",
    ]),
    ("output", [], """\
cmd! "say hello"
cmd! "tellraw @a {{\\"text\\":\\"hi there\\"}}"; 42
fun sum_to(n: int, acc: int): int = if n <= 0 then acc else sum_to(n - 1, acc + n)
sum_to(1000, 0)
fun count(n: int, acc: int): int = if n = 0 then acc else count(n - 1, acc + 1)
count(30000, 0)
""", [
        "[say] hello",
        "[tellraw] hi there",
        "- : int = 42",
        "defined fun sum_to",
        "- : int = 500500",
        "defined fun count",
        "(note: yielded across ...",
        "- : int = 30000",
    ]),
    # Errors are located in the REPL input that holds them; a failed
    # definition is not added, and the session goes on.
    ("errors", [], """\
fun good(x: int): int = x + 1
fun bad(x: int): int =
  let y = x in
  y + true
bad(1)
let x = 1 in
x + true
good(undefined_fn(1))
good(1)
:reset
good(1)
""", [
        "defined fun good",
        "<input 2>:3:5: Type Error: Type mismatch in binary operation "
        "(left operand: int, right operand: bool)",
        "<input 3>:1:1: Type Error: unbound function 'bad'",
        "<input 4>:2:3: Type Error: Type mismatch in binary operation "
        "(left operand: int, right operand: bool)",
        "<input 5>:1:6: Type Error: unbound function 'undefined_fn'",
        "- : int = 2",
        "definitions cleared",
        "<input 7>:1:1: Type Error: unbound function 'good'",
    ]),
    # :load / --include, and :reset keeps --include files.
    ("load", ["--include", "{lib}"], """\
triple(base[0])
:load {lib2}
quad(2) + triple(1)
:reset
triple(1)
quad(1)
:quit
1 + 1
""", [
        "- : int = 300",
        "included {lib2}",
        "- : int = 11",
        "definitions cleared",
        "- : int = 3",
        "<input 4>:1:1: Type Error: unbound function 'quad'",
    ]),
    # Runaway expressions stop: chain limit, tick limit, deep recursion.
    ("limits", ["--chain-limit", "500", "--max-ticks", "3"], """\
fun f(n: int): int = if n = 0 then 0 else 1 + f(n - 1)
f(10)
f(1000)
fun loop(n: int): int = loop(n + 1)
loop(0)
1 + 1
""", [
        "defined fun f",
        "- : int = 10",
        "error: maxCommandChainLength 500 exceeded in ...",
        "defined fun loop",
        "error: maxCommandChainLength 500 exceeded in ...",
        "- : int = 2",
    ]),
    ("ticks", ["--max-ticks", "3"], """\
fun loop(n: int): int = loop(n + 1)
loop(0)
""", [
        "defined fun loop",
        "error: still running after 3 ticks (--max-ticks); evaluation stopped",
    ]),
]


def run_session(name, argv, stdin, expected, subst) -> list:
    argv = [a.format(**subst) for a in argv]
    stdin = stdin.format(**subst)
    expected = [e.format(**subst) for e in expected]
    r = subprocess.run([sys.executable, REPL] + argv, input=stdin,
                       capture_output=True, text=True, timeout=300)
    got = r.stdout.splitlines()
    fails = []
    if r.returncode != 0:
        fails.append(f"{name}: exit {r.returncode}: {r.stderr.strip()[-500:]}")
    for i in range(max(len(got), len(expected))):
        g = got[i] if i < len(got) else "<missing>"
        e = expected[i] if i < len(expected) else "<none>"
        ok = (g.startswith(e[:-3]) if e.endswith("...") else g == e)
        if not ok:
            fails.append(f"{name}: line {i + 1}: got {g!r}, want {e!r}")
            break
    return fails


def main() -> int:
    work = tempfile.mkdtemp(prefix="mcaml_repl_test_")
    lib = os.path.join(work, "lib.mcaml")
    lib2 = os.path.join(work, "lib2.mcaml")
    with open(lib, "w") as f:
        f.write(LIB)
    with open(lib2, "w") as f:
        f.write("fun quad(x: int): int = 4 * x\n")
    subst = {"lib": lib, "lib2": lib2}
    fails = []
    try:
        for name, argv, stdin, expected in SESSIONS:
            fails += run_session(name, argv, stdin, expected, subst)
    finally:
        for p in (lib, lib2):
            os.unlink(p)
        os.rmdir(work)
    for f in fails:
        print("FAIL " + f)
    print(f"REPL {'PASSED' if not fails else 'FAILED'} "
          f"({len(SESSIONS)} scripted sessions)")
    return 0 if not fails else 1


if __name__ == "__main__":
    sys.exit(main())
