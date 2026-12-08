#!/usr/bin/env python3
"""Tests sim.py's maxCommandChainLength emulation.

Model under test (see sim.py): one count per executed function line,
including `execute if/unless` lines whose guards fail and each
`function` line itself; the count restarts at every top-level
run_function; past the limit the rest of the chain is dropped and the
run is recorded in World.chain_aborts.

    python3 tools/test_sim_chain_limit.py
"""
import os
import shutil
import subprocess
import sys
import tempfile

REPO = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
sys.path.insert(0, os.path.join(REPO, "sim"))
import sim  # noqa: E402


def main() -> int:
    work = tempfile.mkdtemp(prefix="mcaml_chain_")
    fails = []

    def check(cond, msg):
        if not cond:
            fails.append(msg)

    try:
        r = subprocess.run([os.path.join(REPO, "mcaml"),
                            "scripts/tests/test_all.mcaml", "-o", work],
                           cwd=REPO, capture_output=True)
        if r.returncode != 0:
            print(r.stderr.decode())
            return 1
        sim.DIR = work
        fib_lines = len(sim.load("fib"))

        # fib(1): no recursion, so every line of fib.mcfunction runs once —
        # the guarded-out recursive branch included.
        w = sim.World(chain_limit=None)
        w.scores["param_0"] = 1
        sim.run_function(w, "fib")
        check(w.chain_count == fib_lines,
              f"fib(1) counted {w.chain_count}, want {fib_lines} "
              "(failed guards must count)")

        # Exact boundary: limit == count runs to completion; count-1 drops
        # the last line (the base case's $ret write).
        for limit, aborted in ((fib_lines, False), (fib_lines - 1, True)):
            w = sim.World(chain_limit=limit)
            w.scores["param_0"] = 1
            w.scores["$ret"] = -99
            sim.run_function(w, "fib")
            check(bool(w.chain_aborts) == aborted,
                  f"limit {limit}: aborts={w.chain_aborts}")
            check((w.scores["$ret"] == -99) == aborted,
                  f"limit {limit}: $ret={w.scores['$ret']}")

        # Each top-level run is a fresh chain.
        w = sim.World(chain_limit=fib_lines)
        for _ in range(3):
            w.scores["param_0"] = 1
            sim.run_function(w, "fib")
        check(not w.chain_aborts, "counter not reset between top-level runs")

        # Nested calls share the caller's chain.
        w = sim.World(chain_limit=None)
        w.scores["param_0"] = 10
        sim.run_function(w, "driver")
        total, ret = w.chain_count, w.scores["$ret"]
        check(total > 1000, f"driver(10) counted only {total}")
        w = sim.World(chain_limit=total)
        w.scores["param_0"] = 10
        sim.run_function(w, "driver")
        check(not w.chain_aborts and w.scores["$ret"] == ret,
              "driver(10) at exactly its own count must complete")
        w = sim.World(chain_limit=total - 1)
        w.scores["param_0"] = 10
        sim.run_function(w, "driver")
        check(len(w.chain_aborts) == 1
              and w.chain_aborts[0]["function"] == "driver",
              f"driver(10) at count-1: aborts={w.chain_aborts}")

        # Defaults: the packer's 10M; MCAML_SIM_CHAIN_LIMIT overrides
        # (0 = unlimited).
        check(sim.World().chain_limit == sim.CHAIN_LIMIT_PACK_DEFAULT,
              "default limit")
        code = ("import sys; sys.path.insert(0, 'sim'); import sim; "
                "print(sim.World().chain_limit)")
        for env, want in (("65536", "65536"), ("0", "None")):
            o = subprocess.run([sys.executable, "-c", code], cwd=REPO,
                               capture_output=True, text=True,
                               env=dict(os.environ, MCAML_SIM_CHAIN_LIMIT=env))
            check(o.stdout.strip() == want,
                  f"MCAML_SIM_CHAIN_LIMIT={env}: got {o.stdout.strip()}")

        # Debugger reports a cut-off run.
        o = subprocess.run([sys.executable, "sim/debug.py", work, "driver",
                            "10", "--chain-limit", "500"], cwd=REPO,
                           input="run\n", capture_output=True, text=True)
        check("[chain limit] maxCommandChainLength 500 exceeded" in o.stdout,
              f"debugger chain-limit report missing:\n{o.stdout}")
    finally:
        shutil.rmtree(work, ignore_errors=True)
    for f in fails:
        print(f"FAIL chain limit: {f}")
    print("PASS sim chain-limit emulation" if not fails
          else "FAIL sim chain-limit emulation")
    return 1 if fails else 0


if __name__ == "__main__":
    sys.exit(main())
