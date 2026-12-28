#!/usr/bin/env python3
"""Mutual tail-call check for scripts/tests/test_mutual_tail.mcaml
(PRODUCTION_PLAN 3a).

Values: every entry's $ret. Runtime model: even_deep(DEEP) at the stock
vanilla maxCommandChainLength (65536) must finish without a chain abort
-- the frame-helper lowering (MCAML_NO_MUTUAL_TAIL=1) overruns it at
this depth -- and mcaml:stk frames must never hold a frame during any
of the mutual-tail chains (each hop used to push one).

    ./mcaml -o build_mt < scripts/tests/test_mutual_tail.mcaml
    python3 tools/sim_check_mutual_tail.py build_mt
"""
import os
import sys

REPO = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
sys.path.insert(0, os.path.join(REPO, "sim"))
import sim  # noqa: E402
import layout  # noqa: E402

VANILLA_CHAIN = 65536
# Per-level chain cost under sim's measured model (2c): new 14 (17 at
# MCAML_O0=1), old frame-helper lowering 22 (25 at O0). 3500 levels: new
# 49015 / 59518 commands, old 77000+ -- over vanilla's 65536 either way.
DEEP = 3500


def main() -> int:
    sim.DIR = os.path.abspath(sys.argv[1] if len(sys.argv) > 1 else "build_mt")

    # Track the deepest mcaml:stk frames list seen at any function entry.
    max_frames = [0]
    real_run = sim.run_function

    def tracking_run(world, name, depth=0, macros=None):
        frames = world.storage.get("mcaml:stk", {}).get("frames")
        if isinstance(frames, list):
            max_frames[0] = max(max_frames[0], len(frames))
        return real_run(world, name, depth, macros)

    sim.run_function = tracking_run

    def run(name, args=(), chain_limit="default"):
        w = sim.World(chain_limit=chain_limit)
        for i, a in enumerate(args):
            w.scores[f"param_{i}"] = a
        if os.path.exists(os.path.join(sim.DIR, "__globals_init.mcfunction")):
            sim.run_function(w, "__globals_init")
        max_frames[0] = 0
        w.scheduled.clear()
        sim.run_function(w, name)
        # The scheduler: recursion has checkpoints, so a long run
        # pauses and finishes on later ticks (each its own chain).
        ticks = 0
        while any(f.rsplit("/", 1)[-1] == "__resume" for f in w.scheduled) \
                and ticks < 100000:
            todo, w.scheduled = w.scheduled, []
            for f in dict.fromkeys(todo):
                sim.run_function(w, f)
            ticks += 1
        return w

    ok = True

    def check(label, got, want):
        nonlocal ok
        if got != want:
            print(f"FAIL: {label} = {got} (want {want})")
            ok = False
        else:
            print(f"OK: {label} = {got}")

    if os.path.exists(os.path.join(sim.DIR, "heap_entry.mcfunction")):
        # scripts/tests/test_mutual_tail_heap.mcaml: the public entry's
        # arena reset must run although the entry ends in a tail call.
        for _ in range(2):
            w = run("heap_entry", (4,))
            check("heap_entry(4)", w.scores.get("$ret", 0), 15)
            check("heap_entry(4) $objpool_next after exit",
                  w.scores.get("$objpool_next", 0), 0)
            check("heap_entry(4) objpool cells after exit",
                  w.storage.get("mcaml:objpool", {}).get("cells"), [])
            check("heap_entry(4) max stk frames", max_frames[0], 0)
        print("MUTUAL_TAIL_HEAP " + ("PASSED" if ok else "FAILED"))
        return 0 if ok else 1

    # (entry, args, want $ret, max mcaml:stk frames or None). A frame
    # bound of 0 = the whole chain is frameless; closure_test keeps the
    # one frame its non-tail closure application f(x) needs at each hop,
    # but it must not stack up across hops.
    cases = [
        ("even_small", (), 11, None),      # non-tail calls
        ("even_deep", (10,), 1, 0),
        ("even_deep", (11,), 0, 0),
        ("even_plus", (10,), 31, None),     # non-tail call: may save
        ("cycle_sum", (7,), 7 + 2 * 6 + 3 * 5 + 4 + 2 * 3 + 3 * 2 + 1, 0),
        ("swap_test", (), 7, 0),
        ("classify_all", (), 4 * 10000 + 7 * 100 + 10, None),
        ("arr_test", (), 1234, 0),
        ("closure_test", (), 14, 1),
        ("ref_test", (), 22, 0),
        ("hop_deep", (60,), 900, 0),       # tail calls through apply
        ("known_conds_test", (), 79, None),
    ]
    for name, args, want, frames in cases:
        w = run(name, args)
        check(f"{name}{args}", w.scores.get("$ret", 0), want)
        if frames is not None:
            got = max_frames[0]
            if got > frames:
                print(f"FAIL: {name}{args} max stk frames = {got} "
                      f"(want <= {frames})")
                ok = False
            else:
                print(f"OK: {name}{args} max stk frames = {got}")

    # tick_guard: the loop's per-invocation budget counter must be reset
    # on the way out even though its exit arm ends in a call. The guarded
    # file is loop_then itself, or loop_then__body when the loop has a
    # preheader (LICM/SR/scalar-LICM wrapper split); its counter is
    # named after that file.
    # The scheduler has no per-loop counter to reset (one global
    # $budget, released by the outermost entry instead): results only.
    if os.environ.get("MCAML_YIELD_UNWIND") != "0":
        for _ in range(2):
            w = run("into_loop", (10,))
            check("into_loop(10)", w.scores.get("$ret", 0), 111)
    else:
        paths = layout.files(sim.DIR)      # flat name -> path (nested-aware)
        gfile = next(f for f in ("loop_then__body", "loop_then")
                     if f in paths
                     and any("$tick_iters_" in l for l in sim.load(paths[f])))
        counter = f"$tick_iters_{gfile}"
        for _ in range(2):
            w = run("into_loop", (10,))
            check("into_loop(10)", w.scores.get("$ret", 0), 111)
            check(f"into_loop(10) {counter} set during the loop",
                  counter in w.scores, True)
            check(f"into_loop(10) {counter} after exit",
                  w.scores.get(counter, 0), 0)
        entry = sim.load(paths[gfile])
        check(f"{gfile} entry file ends with its budget reset",
              entry[-1].startswith(f"scoreboard players set {counter} vars 0"),
              True)

    # A for-loop in tail position still unrolls (regression: Mutual_tail
    # turned the helper call into a TTail before the unroller looked for
    # call sites, leaving a tick-guarded loop).
    w = run("for_tail")
    check("for_tail says (0 to 3: 3 iterations)", w.say.count("tail loop"), 3)
    guarded = sorted(flat for flat, path in layout.files(sim.DIR).items()
                     if flat.startswith("for_tail__for") and any(
                         "$tick_iters_" in l
                         or l.startswith("scoreboard players remove $budget ")
                         for l in sim.load(path)))
    if os.environ.get("MCAML_O0") == "1" or os.environ.get("MCAML_NO_UNROLL") == "1":
        print("   (unroller disabled: for_tail unroll check skipped)")
    else:
        check("for_tail helper unrolled (no tick guard)", guarded, [])

    # Deep mutual recursion at the stock vanilla chain limit.
    w = run("even_deep", (DEEP,), chain_limit=VANILLA_CHAIN)
    check(f"even_deep({DEEP}) chain aborts @ {VANILLA_CHAIN}",
          len(w.chain_aborts), 0)
    check(f"even_deep({DEEP}) @ {VANILLA_CHAIN}", w.scores.get("$ret", 0), 1)
    check(f"even_deep({DEEP}) max stk frames", max_frames[0], 0)
    print(f"   (even_deep({DEEP}) used {w.chain_count} commands)")

    print("MUTUAL_TAIL " + ("PASSED" if ok else "FAILED"))
    return 0 if ok else 1


if __name__ == "__main__":
    sys.exit(main())
