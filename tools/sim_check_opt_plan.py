#!/usr/bin/env python3
"""Checker for scripts/tests/test_opt_plan.mcaml (optimizer plan P1-P3).

Every entry's $ret is checked in every build mode; the shape checks
assert that an optimization FIRED, so each is skipped when its pass is
disabled (its MCAML_NO_* flag or the MCAML_O0 umbrella).

    ./mcaml -o build_opt < scripts/tests/test_opt_plan.mcaml
    python3 tools/sim_check_opt_plan.py build_opt
"""
import os
import subprocess
import sys
import tempfile

REPO = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
sys.path.insert(0, os.path.join(REPO, "sim"))
import sim  # noqa: E402
import layout  # noqa: E402  (flat names in either file layout)


def pass_off(*flags):
    return os.environ.get("MCAML_O0") == "1" or any(
        os.environ.get(f) == "1" for f in flags)


def text_of(build_dir, pred):
    """Concatenated commands of every file whose flat name satisfies pred."""
    out = ""
    for flat, rel in sorted(layout.files(build_dir).items()):
        if pred(flat):
            with open(os.path.join(build_dir, rel + ".mcfunction")) as f:
                out += f.read()
    return out


def main() -> int:
    build_dir = sys.argv[1] if len(sys.argv) > 1 else "build_opt"
    sim.DIR = os.path.abspath(build_dir)
    ok = True

    def report(cond, okmsg, failmsg):
        nonlocal ok
        if cond:
            print(f"OK: {okmsg}")
        else:
            print(f"FAIL: {failmsg}")
            ok = False

    checks = [
        ("licm_const", 205),
        ("licm_reentrant", 861),
        ("licm_unroll", 60),
        ("p2_dot", 70),
        ("p2_hof", 49),
        ("p2_rf_barrier", 22),
    ]
    for name, want in checks:
        w = sim.World()
        sim.run_function(w, name)
        got = w.scores.get("$ret", 0)
        report(got == want, f"{name} = {got}", f"{name} ret={got} (want {want})")

    # P1: the constant loop's wrapper writes $ref_licm_* carriers.
    if pass_off("MCAML_NO_LICM_SCALAR"):
        print("SKIP: licm_const carrier check (scalar LICM disabled)")
    else:
        t = text_of(build_dir, lambda f: f == "licm_const_inner")
        report("$ref_licm_" in t, "licm_const_inner hoists into $ref_licm_*",
               "no $ref_licm_* carrier in licm_const_inner.mcfunction")

    # P1: the __for helper called with hoisted constant bounds still
    # unrolls (no self tail call left in its files).
    if pass_off("MCAML_NO_UNROLL"):
        print("SKIP: licm_unroll shape check (unrolling disabled)")
    else:
        t = text_of(build_dir,
                    lambda f: f.startswith("licm_unroll_loop__for"))
        # P2 inlines the unrolled (loop-free) helper and drops it, so
        # an empty file set also means it unrolled.
        report("return run function" not in t,
               "licm_unroll_loop's __for helper unrolled",
               "licm_unroll_loop's __for helper still loops "
               "(bounds not resolved through $ref_licm_* carriers?)")

    # P2: the dot chain collapsed into p2_dot: no call, no NBT read, and
    # the result is a constant.
    if pass_off("MCAML_NO_INLINE2", "MCAML_NO_INLINE", "MCAML_NO_M3A",
                "MCAML_NO_UNROLL", "MCAML_NO_SROA"):
        print("SKIP: p2_dot shape check (a pass it relies on is disabled)")
    else:
        t = text_of(build_dir, lambda f: f == "p2_dot")
        # MCAML_YIELD_UNWIND=1: every public entry point starts with the
        # busy guard (`… run return run function mcaml:__busy`).
        t = "\n".join(l for l in t.splitlines()
                      if not l.startswith("execute if score $busy "))
        report("function mcaml:" not in t and "data get" not in t
               and "scoreboard players set $ret vars 70" in t
               and not any(f.startswith("dot3__")
                           for f in layout.files(build_dir)),
               "p2_dot folds to $ret = 70 (helpers inlined and dropped)",
               "p2_dot still calls/reads storage or does not fold:\n" + t)

    # P2 Ref_fold must stay tick-safe: compile the tick program with a
    # tiny split budget, interleave another function before every
    # scheduled continuation, and check the ref's final value.
    with tempfile.TemporaryDirectory() as td:
        r = subprocess.run(
            [os.path.join(REPO, "mcaml"),
             os.path.join(REPO, "scripts/tests/test_opt_plan_ticks.mcaml"),
             "-o", td], capture_output=True,
            # MCAML_YIELD_UNWIND=1: a cut pauses only when the tick's
            # budget is spent, so spend it; `other` between ticks is then
            # refused (busy) after writing param_0, as a player's call is.
            env=dict(os.environ, MCAML_TICK_BUDGET="10",
                     **({"MCAML_TICK_COMMANDS": "12"}
                        if os.environ.get("MCAML_YIELD_UNWIND") != "0"
                        else {})))
        if r.returncode != 0:
            report(False, "", "test_opt_plan_ticks.mcaml failed to compile")
        else:
            saved = sim.DIR
            sim.DIR = td
            w = sim.World()
            sim.run_function(w, "__globals_init")
            w.scores["param_0"] = 5
            sim.run_function(w, "big")
            ticks = 0
            while w.scheduled and ticks < 100:
                ticks += 1
                q, w.scheduled = w.scheduled, []
                w.scores["param_0"] = 100
                sim.run_function(w, "other")
                for t in q:
                    sim.run_function(w, t)
            sim.DIR = saved
            refs = {k: v for k, v in w.scores.items()
                    if k.startswith("$ref_r_")}
            report(ticks > 0 and list(refs.values()) == [6],
                   f"ref survives tick_split cuts ({ticks} ticks, {refs})",
                   f"tick-split ref value wrong: {refs} after {ticks} ticks "
                   "(want one $ref_r_* = 6 and at least one tick)")

    print("OPT_PLAN " + ("PASSED" if ok else "FAILED"))
    return 0 if ok else 1


if __name__ == "__main__":
    sys.exit(main())
