#!/usr/bin/env python3
"""Check for scripts/tests/test_hof_inference.mcaml (PRODUCTION_PLAN 2a):
calls through unannotated function-valued parameters are typed by HM
(bool-returning arguments, polymorphic use, forwarding, calls inside
for-loop helpers and lambdas) and compute the right values.

    ./mcaml -o build_hof < scripts/tests/test_hof_inference.mcaml
    python3 tools/sim_check_hof_inference.py build_hof
"""
import os
import sys

REPO = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
sys.path.insert(0, os.path.join(REPO, "sim"))
import sim  # noqa: E402


def main() -> int:
    build_dir = sys.argv[1] if len(sys.argv) > 1 else "build_hof"
    sim.DIR = os.path.abspath(build_dir)

    checks = [
        ("bool_named", 1),
        ("bool_lambda", 1),
        ("int_lambda", 9),
        ("poly_two", 142),
        ("twice_ok", 18),
        ("forward_ok", 10),
        ("sum_map_ok", 14),
        ("compose_ok", 41),
        ("oracle_ok", 1088215),
        ("poly_lam_ok", 105),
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
    print("HOF_INFERENCE " + ("PASSED" if ok else "FAILED"))
    return 0 if ok else 1


if __name__ == "__main__":
    sys.exit(main())
