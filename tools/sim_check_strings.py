#!/usr/bin/env python3
"""Check for scripts/tests/test_strings.mcaml: strings, chars and printing.

The suite is also an OCaml program. Every function must print what OCaml
prints (test_strings.expected, one `## name` section per function; when
`ocaml` is installed, `--record` writes that file again) once any paused run
has been resumed, and leave the heap with nothing but the literals.

    ./mcaml -o build_strings < scripts/tests/test_strings.mcaml
    python3 tools/sim_check_strings.py build_strings
"""
import os
import re
import subprocess
import sys

REPO = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
sys.path.insert(0, os.path.join(REPO, "sim"))
import sim  # noqa: E402

SOURCE = os.path.join(REPO, "scripts", "tests", "test_strings.mcaml")
EXPECTED = SOURCE.replace(".mcaml", ".expected")


def names() -> list[str]:
    with open(SOURCE, encoding="utf-8") as f:
        return re.findall(r"^let (t_\w+) \(\)", f.read(), re.M)


def record() -> None:
    with open(SOURCE, encoding="utf-8") as f:
        src = f.read()
    src = src[:src.rindex("\nlet () =")]
    calls = "".join(f'let () = print_string "## {n}\\n"; {n} ()\n' for n in names())
    p = subprocess.run(["ocaml", "-w", "-a", "/dev/stdin"], input=src + "\n" + calls,
                       capture_output=True, text=True, check=True)
    with open(EXPECTED, "w", encoding="utf-8") as f:
        f.write(p.stdout)


def expected() -> dict[str, str]:
    with open(EXPECTED, encoding="utf-8") as f:
        parts = re.split(r"^## (\w+)\n", f.read(), flags=re.M)
    return dict(zip(parts[1::2], parts[2::2]))


def run(w, name: str) -> None:
    sim.run_function(w, name)
    ticks = 0
    while w.scheduled and ticks < 20_000:
        todo, w.scheduled = w.scheduled, []
        for t in dict.fromkeys(todo):
            sim.run_function(w, t)
        ticks += 1


def main() -> int:
    if "--record" in sys.argv:
        record()
        return 0
    sim.DIR = os.path.abspath(sys.argv[1] if len(sys.argv) > 1 else "build_strings")
    sys.setrecursionlimit(20000)
    want = expected()
    assert list(want) == names(), "run with --record: the suite has changed"
    bad = 0

    def check(name, got, want, w):
        nonlocal bad
        cells = w.storage.get("mcaml:objpool", {}).get("cells", [])
        if got != want or w.chain_aborts or len(cells) != literals:
            print(f"FAIL: {name} printed\n{got}\nwant\n{want}\n"
                  f"{len(w.chain_aborts)} aborts, {len(cells) - literals} cells left")
            bad += 1

    # At load, `let () = ..` prints.
    w = sim.World()
    run(w, "__globals_init")
    literals = len(w.storage["mcaml:rt"]["lits"])
    check("let () = ..", "\n".join(w.chat) + "\n",
          want["t_hello"] + want["t_literals"], w)
    # One world for all: a run must not depend on what the last one left.
    for name in want:
        w.chat.clear()
        run(w, name)
        check(name, "\n".join(w.chat) + "\n", want[name], w)
    print(f"STRINGS {'FAILED' if bad else 'PASSED'} ({len(want)} functions)")
    return 1 if bad else 0


if __name__ == "__main__":
    sys.exit(main())
