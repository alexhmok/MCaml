#!/usr/bin/env python3
"""Regression check for scripts/tests/regression_optimizer_closures.mcaml.

Pins the four 2026-07-14 bug-hunt fixes end-to-end: unroll trip-count
resolution from the per-call-site prefix, strength-reduce multi-def
poisoning (plus a still-fires pin via $ref_sr presence), lambda-
captured refs, and lambda-captured factory/partial-app closures.

    ./mcaml -o build_regr < scripts/tests/regression_optimizer_closures.mcaml
    python3 tools/sim_check_regression.py build_regr
"""
import os
import re
import sys

REPO = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
sys.path.insert(0, os.path.join(REPO, "sim"))
import sim  # noqa: E402
import layout  # noqa: E402  (flat names in either file layout)


def main() -> int:
    build_dir = sys.argv[1] if len(sys.argv) > 1 else "build_regr"
    sim.DIR = os.path.abspath(build_dir)

    checks = [
        ("unroll_stale", 50613),      # 16-iteration over-unroll gave 1583482597
        ("sr_ifmerge_mul", -297),     # carrier rewrite of if-merge gave -17
        ("sr_ifmerge_add", -5),       # gave -11
        ("sr_legit", 38),
        ("lambda_ref_loop", 10),      # was: Undefined variable r_N
        ("lambda_ref_shared", 17),
        ("factory_capture", 17),      # was: closure capture type mismatch
        ("pa_capture", 16),
        ("sr_param_stride", 422),     # latch read clobbered param_N: 404
        ("sr_reenter", 30),           # re-entry reset the carrier: 60
        ("sr_factory", 154),          # re-entry via a closure (IApply): 244
        ("sr_mutual", 26),            # re-entry via another function: 20
        ("sr_tailback", 66),          # callee tail-calls the loop: 120
    ]

    ok = True
    for name, want in checks:
        w = sim.World()
        sim.run_function(w, name)
        got = w.scores.get("$ret", 0)
        if got != want:
            print(f"FAIL: {name} ret={got} (want {want})")
            ok = False
        else:
            print(f"OK: {name} = {got}")

    # The two shape checks below assert that an optimization FIRED, so
    # they only apply when that pass ran. MCAML_O0=1 disables every
    # optimization pass (Cfg.pass_disabled); the values above are still
    # checked in every mode.
    def pass_off(flag):
        return (os.environ.get("MCAML_O0") == "1"
                or os.environ.get(flag) == "1")

    # sr_legit must still be strength-reduced, not just correct: the
    # carrier lives in a $ref_sr_* slot in the emitted commands.
    fired = False
    for flat, rel in layout.files(build_dir).items():
        if flat.startswith("sr_legit_inner"):
            with open(os.path.join(build_dir, rel + ".mcfunction")) as f:
                if "$ref_sr_" in f.read():
                    fired = True
    if pass_off("MCAML_NO_SR"):
        print("SKIP: sr_legit carrier check (strength reduction disabled)")
    elif fired:
        print("OK: sr_legit carrier present ($ref_sr_*)")
    else:
        print("FAIL: no $ref_sr_* slot in sr_legit_inner files — "
              "strength reduction no longer fires")
        ok = False

    # sr_param_loop must still be strength-reduced (its callee cannot
    # reach back), and no latch may add a raw param_N to a carrier.
    sr_text = ""
    for flat, rel in layout.files(build_dir).items():
        if flat.startswith("sr_param_loop"):
            with open(os.path.join(build_dir, rel + ".mcfunction")) as f:
                sr_text += f.read()
    if pass_off("MCAML_NO_SR"):
        print("SKIP: sr_param_loop carrier check (strength reduction disabled)")
    elif "$ref_sr_" not in sr_text:
        print("FAIL: no $ref_sr_* slot in sr_param_loop files")
        ok = False
    elif re.search(r"\$ref_sr_\d+ vars \+= param_", sr_text):
        print("FAIL: sr_param_loop latch adds a raw param_N to a carrier")
        ok = False
    else:
        print("OK: sr_param_loop carrier present, stride read from a $ref_ temp")

    # unroll_stale must actually unroll (3 multiplies, no self-tail),
    # pinning the decline-to-fire flip as well as the trip count.
    body = ""
    for flat, rel in layout.files(build_dir).items():
        if flat.startswith("unroll_stale__for"):
            with open(os.path.join(build_dir, rel + ".mcfunction")) as f:
                body += f.read()
    mults = body.count("*=")
    if pass_off("MCAML_NO_UNROLL"):
        print("SKIP: unroll_stale shape check (unrolling disabled)")
    elif body == "" and not pass_off("MCAML_NO_INLINE2"):
        # Optimizer plan P2 only inlines loop-free leaves: the helper
        # being gone means it was unrolled (the value check above pins
        # the trip count).
        print("OK: unroll_stale unrolled and inlined (P2)")
    elif mults == 3:
        print("OK: unroll_stale unrolled to 3 multiplies")
    else:
        print(f"FAIL: unroll_stale has {mults} '*=' (want exactly 3)")
        ok = False

    print("REGRESSION " + ("PASSED" if ok else "FAILED"))
    return 0 if ok else 1


if __name__ == "__main__":
    sys.exit(main())
