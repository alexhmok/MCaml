#!/usr/bin/env python3
"""accept.py end to end: a good rewrite is accepted and lands in the final
build; a wrong one, one that calls something new, and one for a file the
program does not have are refused and write nothing."""
import os
import shutil
import sys
import tempfile

import accept

PROG = """let relu (x : int) : int = if x >= 0 then x else 0
let rec loop (i : int) (acc : int) : int = if i <= 0 then acc else loop (i - 1) (acc + i % 7)
let main (n : int) : int = let a = loop n 0 in let b = relu (n - 5) in a + b
"""
S = "scoreboard players "
RELU = [S + "set $ret vars 0", S + "operation $ret vars > param_0 vars"]
CASES = [
    ("good", {"relu": RELU}, True),
    ("wrong", {"relu": [S + "set $ret vars 1", RELU[1]]}, False),
    ("new call", {"relu": ["function mcaml:loop"] + RELU}, False),
    ("no such file", {"nope": RELU}, False),
]


def main():
    bad = 0
    tmp = tempfile.mkdtemp(prefix="test_accept_")
    prog = os.path.join(tmp, "p.mcaml")
    with open(prog, "w") as f:
        f.write(PROG)
    for name, files, want in CASES:
        rw, out = os.path.join(tmp, name + "_rw"), os.path.join(tmp, name + "_out")
        os.makedirs(rw)
        for fn, lines in files.items():
            with open(os.path.join(rw, fn + ".mcfunction"), "w") as f:
                f.write("\n".join(lines) + "\n")
        r = accept.accept(prog, rw, out)
        ok = r["accepted"] == want and os.path.exists(out) == want
        if ok and want:
            with open(os.path.join(out, "relu.mcfunction")) as f:
                ok = f.read().splitlines()[-2:] == RELU and r["final_runs"] > 0
        print("PASS" if ok else "FAIL", name, r.get("reason", ""))
        bad += not ok
    shutil.rmtree(tmp, ignore_errors=True)
    return 1 if bad else 0


if __name__ == "__main__":
    sys.exit(main())
