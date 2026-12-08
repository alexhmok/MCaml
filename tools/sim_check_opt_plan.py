#!/usr/bin/env python3
"""Checker for scripts/tests/test_opt_plan.mcaml (optimizer plan P1-P3).

Every entry's $ret is checked in every build mode; the shape checks
assert that an optimization FIRED, so each is skipped when its pass is
disabled (its MCAML_NO_* flag or the MCAML_O0 umbrella).

    ./mcaml -o build_opt < scripts/tests/test_opt_plan.mcaml
    python3 tools/sim_check_opt_plan.py build_opt
"""
import os
import sys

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
        ("sr_down", 415),
        ("sr_step2", 180),
        ("sr_rows", 190),
        ("sr_call", 80),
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
    if pass_off("MCAML_NO_INLINE2"):
        print("SKIP: p2_dot shape check (re-inline round disabled)")
    else:
        t = text_of(build_dir, lambda f: f == "p2_dot")
        report("function mcaml:" not in t and "data get" not in t
               and "scoreboard players set $ret vars 70" in t
               and not any(f.startswith("dot3__")
                           for f in layout.files(build_dir)),
               "p2_dot folds to $ret = 70 (helpers inlined and dropped)",
               "p2_dot still calls/reads storage or does not fold:\n" + t)

    # P3: the step -1 / step +2 loops get a strength-reduction carrier.
    if pass_off("MCAML_NO_SR", "MCAML_NO_SR_STEP"):
        print("SKIP: SR step<>1 carrier check (disabled)")
    else:
        for fn in ("sr_down_inner", "sr_step2_inner", "sr_rows_inner"):
            t = text_of(build_dir, lambda f, fn=fn: f == fn)
            report("$ref_sr_" in t, f"{fn} strength-reduced ($ref_sr_*)",
                   f"no $ref_sr_* carrier in {fn}.mcfunction")

    print("OPT_PLAN " + ("PASSED" if ok else "FAILED"))
    return 0 if ok else 1


if __name__ == "__main__":
    sys.exit(main())
