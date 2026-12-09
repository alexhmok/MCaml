#!/usr/bin/env python3
"""Regression check for scripts/tests/regression_licm_arrays.mcaml.

LICM used to hoist an array literal out of a TCO'd loop even when the
loop (directly, through a callee, or through a re-entrant call of
itself) wrote that array, so writes leaked across iterations.

    ./mcaml -o build_licm < scripts/tests/regression_licm_arrays.mcaml
    python3 tools/sim_check_licm_arrays.py build_licm
"""
import os
import sys

REPO = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
sys.path.insert(0, os.path.join(REPO, "sim"))
import sim  # noqa: E402
import layout  # noqa: E402  (flat names in either file layout)


def main() -> int:
    build_dir = sys.argv[1] if len(sys.argv) > 1 else "build_licm"
    sim.DIR = os.path.abspath(build_dir)

    checks = [
        ("licm_direct", 4),      # hoisted init: 10
        ("licm_callee", 4),      # hoisted init: 10
        ("licm_reentrant", 0),   # hoisted init: 15
        ("licm_readonly", 14),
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

    # The read-only loop must still be hoisted (wrapper + __body split),
    # unless LICM is off.
    licm_off = (os.environ.get("MCAML_O0") == "1"
                or os.environ.get("MCAML_NO_LICM") == "1")
    if not licm_off:
        if "licm_ro_loop__body" not in layout.files(build_dir):
            print("FAIL: licm_ro_loop was not LICM-split (no __body file)")
            ok = False
        else:
            print("OK: licm_ro_loop still hoisted")

    print("PASS" if ok else "FAILED")
    return 0 if ok else 1


if __name__ == "__main__":
    sys.exit(main())
