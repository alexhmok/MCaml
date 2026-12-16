#!/usr/bin/env python3
"""Tests sim.py's maxCommandChainLength emulation.

Model under test (see sim.py; measured on a vanilla 26.3 server,
2026-12-08): 1 per function invocation (the top-level run included), 1
per execute subcommand (`if`/`unless`/`store`, counted even after an
earlier condition failed), 1 for the terminal command when reached
(`return <n>` and the `function` line itself are free), nothing for `#`
lines; the count restarts at every top-level run_function; past the
limit the rest of the chain is dropped and the run is recorded in
World.chain_aborts. The per-form costs are pinned by the hand-written
cases in verify/tests/chain_cost/ (`# cost: N` headers, the numbers the
server measured; `verify/diff_server.py chain-cases` re-measures them).

    python3 tools/test_sim_chain_limit.py
"""
import os
import re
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
                           cwd=REPO, capture_output=True,
                           # markers + debuginfo.json for the debugger
                           # session; `#` lines are never counted. The
                           # exact boundaries and helper names below pin
                           # the flat layout, so arm outlining and the
                           # nested file layout are forced off.
                           env=dict({k: v for k, v in os.environ.items()
                                     if not k.startswith(("MCAML_OUTLINE",
                                                          "MCAML_NESTED",
                                                          "MCAML_O0",
                                                          "MCAML_YIELD_UNWIND",
                                                          "MCAML_NO_"))},
                                    MCAML_DEBUG_INFO="1",
                                    # the exact boundaries below pin the
                                    # legacy tick_guard build
                                    MCAML_YIELD_UNWIND="0"))
        if r.returncode != 0:
            print(r.stderr.decode())
            return 1
        # Per-form costs measured on the server.
        cases = os.path.join(REPO, "verify", "tests", "chain_cost")
        sim.DIR = cases
        for f in sorted(os.listdir(cases)):
            if not f.startswith("c_"):
                continue
            fn = f[:-len(".mcfunction")]
            with open(os.path.join(cases, f)) as fh:
                want = int(re.search(r"^# cost: (\d+)", fh.read(), re.M)[1])
            w = sim.World(chain_limit=None)
            sim.run_function(w, fn)
            check(w.chain_count == want,
                  f"{fn}: counted {w.chain_count}, server measured {want}")
            for limit, aborted in ((want + 1, False), (want, False),
                                   (want - 1, True)):
                w = sim.World(chain_limit=limit)
                sim.run_function(w, fn)
                # At exactly its cost a run completes, except that a free
                # trailing `return <n>` is still dropped once the quota
                # is used up (vanilla checks the quota before EVERY
                # command; measured: a dropped `return 7` leaves an
                # `execute store … run function` without a result).
                if limit == want and w.chain_aborts and \
                        w.chain_aborts[0]["command"].startswith("return "):
                    continue
                check(bool(w.chain_aborts) == aborted,
                      f"{fn} at limit {limit}: aborts={w.chain_aborts}")
        sim.DIR = work
        w = sim.World(chain_limit=None)
        w.scores["param_0"] = 1
        sim.run_function(w, "fib")
        fib_count = w.chain_count

        # Exact boundary: limit == count runs to completion; count-1 drops
        # the last line (the base case's $ret write).
        for limit, aborted in ((fib_count, False), (fib_count - 1, True)):
            w = sim.World(chain_limit=limit)
            w.scores["param_0"] = 1
            w.scores["$ret"] = -99
            sim.run_function(w, "fib")
            check(bool(w.chain_aborts) == aborted,
                  f"limit {limit}: aborts={w.chain_aborts}")
            check((w.scores["$ret"] == -99) == aborted,
                  f"limit {limit}: $ret={w.scores['$ret']}")

        # Each top-level run is a fresh chain.
        w = sim.World(chain_limit=fib_count)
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
        # The abort is raised BEFORE the overrunning command: the world is
        # the state after the last command that fit, and the record names
        # the dropped command and the call stack it was in.
        last = sim.load("driver")[-1]
        a = w.chain_aborts[0] if w.chain_aborts else {}
        check(a.get("stack") == ["driver"] and a.get("command") == last,
              f"driver(10) at count-1: record {a}, want stack ['driver'] "
              f"and command {last!r}")
        check(w.chain_count == total - 1,
              f"count after abort {w.chain_count}, want {total - 1}")
        w = sim.World(chain_limit=500)
        w.scores["param_0"] = 10
        sim.run_function(w, "driver")
        st = w.chain_aborts[0]["stack"] if w.chain_aborts else []
        # driver reaches fib directly or through a driver_callN helper
        # (MCAML_NO_CALL_WINDOWS=1), so only the shape is pinned.
        check(st[:1] == ["driver"] and st.count("fib") >= 5
              and st[-1] == w.chain_aborts[0]["at"],
              f"driver(10) at 500: stack {st}")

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

        # Debugger stops before the overrunning command with the stack
        # intact, then reports the drop with the same call stack the sim
        # recorded above (where exactly the 500th command falls depends on
        # the build's calling convention, so it is read from that record).
        o = subprocess.run([sys.executable, "sim/debug.py", work, "driver",
                            "10", "--chain-limit", "500"], cwd=REPO,
                           input="run\nbt\ninfo locals\nup\nprint n\nc\n",
                           capture_output=True, text=True)
        out = o.stdout
        want = ["[chain limit reached] maxCommandChainLength 500 used up",
                f"  {st[-1]}: ",
                "Stopped in fib at test_all.mcaml:35",
                "#5  fib", "driver at test_all.mcaml:47",
                "n = ", "#1  fib", "n = ",
                "[chain limit] maxCommandChainLength 500 exceeded in "
                f"mcaml:{st[-1]}",
                "call stack: " + " > ".join(st),
                "[program exited] driver returned"]
        pos = 0
        for wnt in want:
            i = out.find(wnt, pos)
            if i < 0:
                check(False, f"debugger transcript missing {wnt!r}:\n{out}")
                break
            pos = i + len(wnt)
    finally:
        shutil.rmtree(work, ignore_errors=True)
    for f in fails:
        print(f"FAIL chain limit: {f}")
    print("PASS sim chain-limit emulation" if not fails
          else "FAIL sim chain-limit emulation")
    return 1 if fails else 0


if __name__ == "__main__":
    sys.exit(main())
