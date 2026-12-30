#!/usr/bin/env python3
"""Check for scripts/tests/test_mutable.mcaml: refs, records with mutable
fields and array literals as values.

The entries run in source order in one world. Each must return OCaml's
result (below) once any paused run has been resumed, and leave nothing on
the heap but the top-level arrays that live there. The program is checked
in the build given, with every ref and array literal on the heap, and with
a budget so small that nearly every loop pauses.

    ./mcaml -o build_mutable < scripts/tests/test_mutable.mcaml
    python3 tools/sim_check_mutable.py build_mutable
"""
import os
import re
import subprocess
import sys
import tempfile

REPO = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
sys.path.insert(0, os.path.join(REPO, "sim"))
import sim  # noqa: E402

SOURCE = os.path.join(REPO, "scripts", "tests", "test_mutable.mcaml")

WANT = {
    "t_param": 7, "t_alias": 7, "t_result": 12, "t_factory": 121,
    "t_factory_arg": 26, "t_recursion": 15, "t_mutual": 46, "t_down": 6,
    "t_list": 36, "t_swap": 21, "t_swap_self": 4, "t_nested": 4,
    "t_repoint": 19, "t_poly": 21, "t_incr": 4, "t_incr_value": 36,
    "t_incr_element": 4, "t_operators": 75, "t_choose": 56, "t_ref_of_fun": 52,
    "t_loop_refs": 321, "t_reenter_closure": 21, "t_field": 94,
    "t_field_alias": 9, "t_read_store_read": 71234, "t_generic": 51,
    "t_copy": 195, "t_twins": 51, "t_stack": 32, "t_captured_field": 15,
    "t_cycle": 1, "t_field_in_loop": 75, "t_field_in_branch": 11,
    "t_match_then_store": 146, "t_lit_arg": 10, "t_lit_result": 111,
    "t_row": 66, "t_lit_recursion": 11, "t_lit_tree": 7, "t_empty": 0,
    "t_jagged": 6, "t_lit_alias": 5, "t_lit_closure": 9, "t_specialized": 49,
    "t_float_matrix": 8,
    "t_fun_elements": 12, "t_grid": 54, "t_library": 127,
    "t_library_empty": 0, "t_table": 61, "t_table_again": 62, "t_weights": 5,
    "t_memo": 89, "t_pause": 112240, "t_region": 313,
}


def run(outdir: str, label: str, names: list, permanent: int) -> int:
    sim.DIR = os.path.abspath(outdir)
    bad = 0
    w = sim.World()
    sim.run_function(w, "__globals_init")
    for name in names:
        sim.run_function(w, name)
        ticks = 0
        while w.scheduled and ticks < 100_000:
            todo, w.scheduled = w.scheduled, []
            for t in dict.fromkeys(todo):
                sim.run_function(w, t)
            ticks += 1
        got = w.scores.get("$ret")
        cells = w.storage.get("mcaml:objpool", {}).get("cells", [])
        if got != WANT[name] or w.chain_aborts or len(cells) != permanent:
            print(f"FAIL [{label}]: {name} = {got} (want {WANT[name]}), "
                  f"{len(w.chain_aborts)} aborts, {len(cells)} cells left "
                  f"(want {permanent})")
            bad += 1
    if os.environ.get("MCAML_YIELD_UNWIND") != "0":
        # An assertion that fails drops the run's cells, not the arrays.
        sim.run_function(w, "failed_run")
        while w.scheduled:
            todo, w.scheduled = w.scheduled, []
            for t in dict.fromkeys(todo):
                sim.run_function(w, t)
        cells = w.storage["mcaml:objpool"]["cells"]
        if len(cells) != permanent or cells[0]["a"] != [10, 22, 31]:
            print(f"FAIL [{label}]: cells after a failed run: {cells}")
            bad += 1
    return bad


def main() -> int:
    sys.setrecursionlimit(20000)
    with open(SOURCE, encoding="utf-8") as f:
        src = f.read()
    names = re.findall(r"^let (t_\w+) \(\)", src, re.M)
    assert sorted(names) == sorted(WANT), "entries and expected values differ"
    given = sys.argv[1] if len(sys.argv) > 1 else "build_mutable"
    all_heap = os.environ.get("MCAML_NO_FIXED_REFS") == "1"
    # `table` and `weights` are used as values; `memo` only by index.
    bad = run(given, "given", names, 3 if all_heap else 2)
    builds = {"all on the heap": {"MCAML_NO_FIXED_REFS": "1"}}
    if os.environ.get("MCAML_YIELD_UNWIND") != "0":
        tiny = {"MCAML_TICK_COMMANDS": "60", "MCAML_TICK_BUDGET": "20"}
        builds["pausing"] = tiny
        builds["pausing, all on the heap"] = dict(
            tiny, MCAML_NO_FIXED_REFS="1")
    for label, env in builds.items():
        with tempfile.TemporaryDirectory(prefix="mcaml_mutable_") as d:
            subprocess.run([os.path.join(REPO, "mcaml"), SOURCE, "-o", d],
                           env=dict(os.environ, **env), check=True,
                           capture_output=True)
            bad += run(d, label, names,
                       3 if env.get("MCAML_NO_FIXED_REFS") or all_heap else 2)
    print(f"MUTABLE {'FAILED' if bad else 'PASSED'} ({len(names)} functions, "
          f"{len(builds) + 1} builds)")
    return 1 if bad else 0


if __name__ == "__main__":
    sys.exit(main())
