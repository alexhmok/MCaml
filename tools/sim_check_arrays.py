#!/usr/bin/env python3
"""Check for scripts/tests/test_arrays.mcaml: arrays as ordinary values.

Every entry must return the value below once any paused run has been
resumed, and leave the heap empty.

    ./mcaml -o build_arrays < scripts/tests/test_arrays.mcaml
    python3 tools/sim_check_arrays.py build_arrays
"""
import os
import re
import sys

REPO = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
sys.path.insert(0, os.path.join(REPO, "sim"))
import sim  # noqa: E402

SOURCE = os.path.join(REPO, "scripts", "tests", "test_arrays.mcaml")

WANT = {
    "t_return": 14, "t_alias": 50, "t_branches": 9219,
    "t_make_0": 0, "t_make_1": 1007, "t_make_13": 13091,
    "t_make_64": 64064, "t_make_neg": 0, "t_big": 100003,
    "t_independent3": 51,
    "t_bool": 10, "t_float": 245760, "t_lists": 154, "t_nested": 73072,
    "t_shared_rows": 8, "t_funs": 50, "t_partial": 35,
    "t_record": 41, "t_tuple": 7, "t_list_of_arrays": 34, "t_ctor": 1508,
    "t_closure": 43, "t_ref": 11, "t_poly": 124, "t_inferred": 7,
    "t_recursion": 6, "t_oob2": 51, "t_order": 123,
    "t_literal": 24, "t_matrix1": 59, "t_region": 4521,
}


def main() -> int:
    sim.DIR = os.path.abspath(sys.argv[1] if len(sys.argv) > 1 else "build_arrays")
    sys.setrecursionlimit(20000)
    with open(SOURCE, encoding="utf-8") as f:
        declared = re.findall(r"^let (t_\w+) \(\)", f.read(), re.M)
    assert sorted(declared) == sorted(WANT), "entries and expected values differ"
    bad = 0
    for name in declared:
        w = sim.World()
        sim.run_function(w, name)
        ticks = 0
        while w.scheduled and ticks < 10_000:
            todo, w.scheduled = w.scheduled, []
            for t in dict.fromkeys(todo):
                sim.run_function(w, t)
            ticks += 1
        got = w.scores.get("$ret")
        cells = w.storage.get("mcaml:objpool", {}).get("cells", [])
        if got != WANT[name] or w.chain_aborts or cells:
            print(f"FAIL: {name} = {got} (want {WANT[name]}), "
                  f"{len(w.chain_aborts)} aborts, {len(cells)} cells left")
            bad += 1
    print(f"ARRAYS {'FAILED' if bad else 'PASSED'} ({len(declared)} functions)")
    return 1 if bad else 0


if __name__ == "__main__":
    sys.exit(main())
