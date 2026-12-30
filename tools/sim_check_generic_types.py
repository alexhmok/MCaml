#!/usr/bin/env python3
"""Check for scripts/tests/test_generic_types.mcaml: type variables in
annotations, records with type parameters, functions used at several types.

Every `let t_NAME () = .. (* N *)` in the source must return N.

    ./mcaml -o build_generic_types < scripts/tests/test_generic_types.mcaml
    python3 tools/sim_check_generic_types.py build_generic_types
"""
import os
import re
import sys

REPO = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
sys.path.insert(0, os.path.join(REPO, "sim"))
import sim  # noqa: E402

SOURCE = os.path.join(REPO, "scripts", "tests", "test_generic_types.mcaml")


def main() -> int:
    sim.DIR = os.path.abspath(sys.argv[1] if len(sys.argv) > 1 else "build_generic_types")
    sys.setrecursionlimit(20000)
    with open(SOURCE, encoding="utf-8") as f:
        text = f.read()
    wanted = re.findall(r"^let (t_\w+) \(\)[^\n]*?\(\* (-?\d+) \*\)$", text, re.M)
    assert [n for n, _ in wanted] == re.findall(r"^let (t_\w+)", text, re.M), \
        "an entry has no expected value"
    bad = 0
    for name, want in wanted:
        w = sim.World()
        sim.run_function(w, name)
        got = "chain limit" if w.chain_aborts else w.scores.get("$ret")
        if got != int(want):
            print(f"FAIL: {name} = {got} (want {want})")
            bad += 1
    print(f"GENERIC TYPES {'FAILED' if bad else 'PASSED'} ({len(wanted)} functions)")
    return 1 if bad else 0


if __name__ == "__main__":
    sys.exit(main())
