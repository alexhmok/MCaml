#!/usr/bin/env python3
"""Multi-invocation budget check for scripts/tests/multirun_guard.mcaml.

A second run of the same loop in one session must start with a full
budget: with what run 1 left over it could pause mid-run even though it
fits comfortably, and a player reading $ret would see a stale result. sim.py models `schedule` as a no-op, so a premature
yield shows up here as run 2 returning run 1's stale $ret.

    ./mcaml -o build_multirun < scripts/tests/multirun_guard.mcaml
    python3 tools/sim_check_multirun.py build_multirun
"""
import os
import re
import sys

REPO = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
sys.path.insert(0, os.path.join(REPO, "sim"))
import sim  # noqa: E402
import layout  # noqa: E402  (flat names in either file layout)


def guard_limit(build_dir: str) -> int:
    """Iterations of msum one budget pays for: the budget / the price in
    its checkpoint. That sits in the file every iteration re-enters: msum
    itself, msum__body when LICM gave msum a preheader wrapper, or
    msum__e0 when the scheduler moved a loop entry behind its busy
    guard."""
    files = layout.files(build_dir)
    for name in ("msum__body", "msum__e0", "msum"):
        if name not in files:
            continue
        with open(os.path.join(build_dir, files[name] + ".mcfunction")) as f:
            for line in f:
                m = re.match(r'scoreboard players remove \$budget vars (\d+)$',
                             line)
                if m:
                    refill = files["__budget_refill"]
                    with open(os.path.join(build_dir,
                                           refill + ".mcfunction")) as g:
                        n = int(re.search(r'set \$budget vars (\d+)', g.read())
                                .group(1))
                    # One checkpoint charges K iterations when the loop
                    # is chained through K - 1 copies (<name>__u<i>).
                    k = 1 + sum(1 for f in files
                                if re.fullmatch(re.escape(name) + r"__u\d+", f))
                    return n // int(m.group(1)) * k
    raise SystemExit("FAIL: no checkpoint found for msum")


def run_msum(w: "sim.World", lo: int, n: int, acc0: int) -> int:
    w.scores["param_0"] = lo
    w.scores["param_1"] = n
    w.scores["param_2"] = acc0
    sim.run_function(w, "msum")
    return w.scores.get("$ret", 0)


def main() -> int:
    build_dir = sys.argv[1] if len(sys.argv) > 1 else "build_multirun"
    sim.DIR = os.path.abspath(build_dir)

    limit = guard_limit(build_dir)
    # Each run makes n+1 iterations. Pick n so one run fits well
    # under the limit but two consecutive runs cross it: with a stale
    # budget, run 2 pauses mid-loop.
    n = (3 * limit) // 4
    if n < 2:
        raise SystemExit(f"FAIL: guard limit {limit} too small to exercise")
    expect1 = n * (n + 1) // 2
    offset = 10_000_000
    expect2 = offset + expect1

    w = sim.World()
    ret1 = run_msum(w, 1, n, 0)
    ret2 = run_msum(w, 1, n, offset)

    ok = True
    if ret1 != expect1:
        print(f"FAIL: run 1 ret={ret1} (want {expect1})")
        ok = False
    if ret2 != expect2:
        print(f"FAIL: run 2 ret={ret2} (want {expect2}) — stale "
              f"budget carried over from run 1 caused a "
              f"premature mid-run pause (limit={limit}, n={n})")
        ok = False
    if ok:
        print(f"OK: two back-to-back runs of a guarded loop both completed "
              f"(limit={limit}, n={n} entries per run)")
    print("MULTIRUN " + ("PASSED" if ok else "FAILED"))
    return 0 if ok else 1


if __name__ == "__main__":
    sys.exit(main())
