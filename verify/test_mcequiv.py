#!/usr/bin/env python3
"""mcequiv.py's handling of a lean that does not finish normally.

A lean stopped in the middle of its output, by the wall clock or from outside
(out of memory), must give a `timeout`: not a crash, and never `proved`.
Needs no Lean: a shell script stands in for it.
"""
import os
import stat
import sys
import tempfile
import types

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import mcequiv  # noqa: E402

PROVED = "'verified' depends on axioms: [propext]\\n"
# Cut inside the three bytes of a dagger.
CUT = "x v\\342\\234"

CASES = [  # name, script, expected verdict
    ("finished", f"printf \"{PROVED}\"", "proved"),
    ("wall clock", f"printf \"{PROVED}{CUT}\"; sleep 30", "timeout"),
    ("killed", f"printf \"{PROVED}{CUT}\"; kill -9 $$", "timeout"),
    ("failed", f"printf \"{PROVED}\"; exit 1", "error"),
    ("no axioms line", "true", "error"),
    ("sorry", "printf \"'verified' depends on axioms: [propext, sorryAx]\\n\"", "error"),
]


def main() -> int:
    bad = 0
    with tempfile.TemporaryDirectory() as tmp:
        for name, script, want in CASES:
            lean = os.path.join(tmp, "lean")
            with open(lean, "w") as f:
                f.write("#!/bin/sh\n" + script + "\n")
            os.chmod(lean, os.stat(lean).st_mode | stat.S_IXUSR)
            mcequiv._LEAN_ENV = (lean, dict(os.environ))
            path = os.path.join(tmp, "x.lean")
            open(path, "w").close()
            gen = types.SimpleNamespace(returncode=0, stdout="", stderr="")
            try:
                got = mcequiv._check_gen(tmp, tmp, "f", 10, True, 2, path, gen, set())["verdict"]
            except Exception as e:  # noqa: BLE001
                got = f"crash: {type(e).__name__}"
            ok = got == want
            bad += not ok
            print(f"{'PASS' if ok else 'FAIL'} {name}: {got} (expected {want})")
    return 1 if bad else 0


if __name__ == "__main__":
    sys.exit(main())
