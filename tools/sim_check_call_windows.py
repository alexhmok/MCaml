#!/usr/bin/env python3
"""Call-window check for scripts/tests/test_call_windows.mcaml
(PRODUCTION_PLAN 3b).

Values for every entry, plus the deepest mcaml:stk frames list seen:
non-recursive calls must not push a frame at all (a caller's slots sit
above every slot its callees use), recursion still does.

    ./mcaml -o build_cw < scripts/tests/test_call_windows.mcaml
    python3 tools/sim_check_call_windows.py build_cw
"""
import os
import sys

REPO = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
sys.path.insert(0, os.path.join(REPO, "sim"))
import sim  # noqa: E402
import layout  # noqa: E402


def main() -> int:
    sim.DIR = os.path.abspath(sys.argv[1] if len(sys.argv) > 1 else "build_cw")
    max_frames = [0]
    real_run = sim.run_function

    def tracking_run(world, name, depth=0, macros=None):
        frames = world.storage.get("mcaml:stk", {}).get("frames")
        if isinstance(frames, list):
            max_frames[0] = max(max_frames[0], len(frames))
        return real_run(world, name, depth, macros)

    sim.run_function = tracking_run
    ok = True

    def fail(msg):
        nonlocal ok
        print("FAIL: " + msg)
        ok = False

    # (entry, $ret, max frames). Expected values were computed by the
    # pre-3b build (MCAML_NO_CALL_WINDOWS=1); frame bounds: 0 where the
    # call graph under the entry is acyclic, the recursion depth where it
    # is not (walk: 20 levels; fibw(12): 11 levels; ev2/od2(9): 9;
    # cd_count(6) through its closure: 2 per level).
    cases = [
        ("chain_test", 5777174, 0),
        ("fib_test", 1440, 11),
        ("walk_test", 829, 20),
        ("mutual_test", 10, 9),
        ("closure_test", 246120, 0),
        # recursion through apply: cd_count -> closure -> cd_count, 6
        # levels, one frame each (the save of `a` across f(...)) plus
        # at most one per level inside the lambda.
        ("cd_test", 69, 12),
        ("guarded_test", 38000, 0),
        ("cmd_test", 1660, 0),
    ]
    for name, want, frames in cases:
        w = sim.World()
        max_frames[0] = 0
        sim.run_function(w, name)
        got = w.scores.get("$ret", 0)
        if got != want:
            fail(f"{name} = {got} (want {want})")
        else:
            print(f"OK: {name} = {got}")
        if max_frames[0] > frames:
            fail(f"{name} max stk frames = {max_frames[0]} (want <= {frames})")
        else:
            print(f"OK: {name} max stk frames = {max_frames[0]}")
        left = w.storage.get("mcaml:stk", {}).get("frames")
        if left:
            fail(f"{name} left {len(left)} frames on the stack")

    # No frame-pushing helper for the acyclic part of the call graph
    # (a guarded call keeps a frameless _callN dispatch helper).
    files = layout.files(sim.DIR)
    for f in ("lvl1", "lvl2", "chain_test", "closure_test", "fib_test",
              "guarded"):
        helpers = sorted(n for n, p in files.items()
                         if n.startswith(f + "_call") and any(
                             "mcaml:stk frames append" in l
                             for l in sim.load(p)))
        if helpers:
            fail(f"{f} still has save/restore helpers {helpers}")
        else:
            print(f"OK: {f} has no frame-pushing _callN helper")

    print("CALL_WINDOWS " + ("PASSED" if ok else "FAILED"))
    return 0 if ok else 1


if __name__ == "__main__":
    sys.exit(main())
