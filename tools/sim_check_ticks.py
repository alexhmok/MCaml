#!/usr/bin/env python3
"""Stock-vanilla tick check: every repo entry point that is meant to
spread its work across ticks must fit each tick's command chain under
vanilla's default maxCommandChainLength (65536).

Each program is compiled with the default tick settings (plus the flags
its documentation prescribes) and run through sim/sim.py with
World(chain_limit=65536) — the sim charges exactly what a vanilla 26.3
server charges (PR #18) — replaying every `schedule`d function as a
later tick (sim/ticks.py), each tick a fresh chain. A chain abort
anywhere fails the check. Where the result is pinned (the async loop,
S8, msum, the classifier's votes) it is checked too.

Also checked:
  * three generated programs that used to be cut off mid-chain: a
    guard-heavy straight-line function (tick_split counted lines, not
    vanilla's charge), a function making many calls (callees weren't
    counted), and a loop whose body is a third of the budget (the
    scheduler let one unit per tick run uncharged);
  * the graph demo at the stock limit and at the packer's 10,000,000:
    each algorithm must end in exactly the state (scores, recolor
    stream, heap) of an unguarded, unsplit reference build.

Builds always use the default optimizer and scheduler (MCAML_O0,
MCAML_NO_*, MCAML_YIELD_UNWIND are ignored): the legacy tick_guard
prices loops by line count and does not meet this bound.

    python3 tools/sim_check_ticks.py
"""
import json
import os
import subprocess
import sys
import tempfile
import shutil

REPO = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
sys.path.insert(0, os.path.join(REPO, "sim"))
import sim  # noqa: E402
import ticks  # noqa: E402

VANILLA = sim.CHAIN_LIMIT_VANILLA
PACK = sim.CHAIN_LIMIT_PACK_DEFAULT
# MCAML_BIN: compiler to test (default: this checkout's ./mcaml).
MCAML = os.environ.get("MCAML_BIN", os.path.join(REPO, "mcaml"))
MAX_TICKS = 20000
fails = []
WORK = ""


def build(label, sources, env=None):
    out = os.path.join(WORK, label)
    os.makedirs(out, exist_ok=True)
    src = b"".join(open(os.path.join(REPO, s), "rb").read() for s in sources)
    keep = {k: v for k, v in os.environ.items()
            if not k.startswith(("MCAML_TICK", "MCAML_LOOP_ITER",
                                 "MCAML_CHAIN_LIMIT",
                                 "MCAML_NO_", "MCAML_O0",
                                 "MCAML_YIELD_UNWIND", "MCAML_SPLIT_BY_LINES"))}
    r = subprocess.run([MCAML, "-o", out], input=src,
                       capture_output=True, env=dict(keep, **(env or {})))
    if r.returncode != 0:
        raise SystemExit(f"compile {label} failed:\n{r.stderr.decode()}")
    return out


def drive(label, outdir, entries, setup=None, limit=VANILLA):
    """Run [entries] in order (each a top-level chain at the current
    tick, after replaying everything the previous one scheduled)."""
    sim.DIR = outdir
    w = sim.World(chain_limit=limit)
    if os.path.exists(os.path.join(outdir, "__globals_init.mcfunction")):
        sim.run_function(w, "__globals_init")
    if setup:
        setup(w)
    t = ticks.Ticker(w, outdir)
    for e in entries:
        t.run(e)
        if not t.drain(max_ticks=MAX_TICKS):
            fails.append(f"{label}: {e} still scheduling after "
                         f"{MAX_TICKS} ticks")
            break
    biggest = max(c for _, _, c in t.chains)
    if w.chain_aborts and limit is not None:
        a = w.chain_aborts[0]
        fails.append(f"{label}: {len(w.chain_aborts)} chain abort(s) at "
                     f"{limit}; first in {a['function']} "
                     f"(stack {' > '.join(a['stack'][-3:])})")
    return w, t, biggest


def report(label, t, biggest):
    print(f"{label}: {len(t.chains)} chains over {t.tick} ticks, "
          f"largest {biggest}")


def check(label, cond, msg):
    if not cond:
        fails.append(f"{label}: {msg}")


def main() -> int:
    global WORK
    WORK = tempfile.mkdtemp(prefix="mcaml_ticks_")
    try:
        # mc_test_suite async_start: sum(1..60000) across ticks.
        d = build("suite", ["lib/math.mcaml",
                            "scripts/tests/mc_test_suite.mcaml"])
        w, t, big = drive("async_sum", d, ["async_start"])
        report("async_sum", t, big)
        check("async_sum", w.scores.get("$async_done") == 1
              and w.scores.get("$ret") == 1_800_030_000
              and w.scores.get("$async_exit_runs") == 1,
              f"done={w.scores.get('$async_done')} ret={w.scores.get('$ret')}")
        check("async_sum", t.tick >= 1, "never yielded")

        # stress_test S8: stress_loop(1..5000) with a array through TCO.
        d = build("stress", ["lib/math.mcaml",
                             "scripts/tests/stress_test.mcaml"])

        def s8_params(w):
            for i, v in enumerate([1, 5000, 0, 0, 0, 0, 0]):
                w.scores[f"param_{i}"] = v
        w, t, big = drive("S8", d, ["stress_loop"], setup=s8_params)
        report("S8 stress_loop", t, big)
        check("S8", w.scores.get("$ret") == 16392449
              and w.scores.get("$stress_done") == 1,
              f"ret={w.scores.get('$ret')}")

        # multirun_guard msum: two back-to-back long runs.
        d = build("multirun", ["scripts/tests/multirun_guard.mcaml"])
        n = 200_000

        def msum_params(acc0):
            def f(w):
                w.scores.update(param_0=1, param_1=n, param_2=acc0)
            return f
        w, t, big = drive("msum", d, ["msum"], setup=msum_params(0))
        report("msum", t, big)
        check("msum", w.scores.get("$ret") == _wrap(n * (n + 1) // 2),
              f"ret={w.scores.get('$ret')}")

        # demo_classifier, with its documented flag and with defaults;
        # votes must match an unguarded, unlimited reference run.
        ref = build("classifier_ref", ["scripts/demos/demo_classifier.mcaml"],
                    {"MCAML_NO_TICK_GUARD": "1", "MCAML_NO_TICK_SPLIT": "1"})

        def zero_param(w):
            w.scores["param_0"] = 0
        wr, _, _ = drive("classifier_ref", ref, ["main"], setup=zero_param,
                         limit=None)
        want = {k: v for k, v in wr.scores.items()
                if k.startswith("$ref_votes")}
        check("classifier_ref", sum(want.values()) > 0, f"votes {want}")
        # (Its header used to prescribe MCAML_LOOP_ITER_LIMIT=30, sized
        # with the old one-command-per-line model; at the real cost that
        # overruns 65536, and the default per-loop limit now fits.)
        d = build("classifier", ["scripts/demos/demo_classifier.mcaml"])
        w, t, big = drive("classifier", d, ["main"], setup=zero_param)
        report("classifier", t, big)
        got = {k: w.scores.get(k) for k in want}
        check("classifier", got == want, f"votes {got} != {want}")
        check("classifier", t.tick >= 1, "never yielded")

        # Generated programs, at the stock limit and a tenth of it.
        for name, text, fn, arg, want, n in generated():
            path = os.path.join(WORK, name + ".mcaml")
            with open(path, "w") as f:
                f.write(text)
            for limit in (VANILLA, VANILLA // 10):
                label = f"{name}@{limit}"
                d = build(label, [path], {"MCAML_CHAIN_LIMIT": str(limit)})
                w, t, big = drive(label, d, [fn], limit=limit,
                                  setup=lambda w: w.scores.update(param_0=arg))
                report(label, t, big)
                got = (w.scores.get("$ret"), w.scores.get("$n"))
                check(label, got == (want, n), f"(ret, n) {got} != {(want, n)}")
                if n > limit:        # the increments alone need two ticks
                    check(label, t.tick >= 1, "never yielded")

        # Graph demo, end states against a reference.
        srcs = ["scripts/demos/graph_world.mcaml",
                "scripts/demos/graph_algos.mcaml"]
        ref = build("graph_ref", srcs, {"MCAML_NO_TICK_GUARD": "1",
                                        "MCAML_NO_TICK_SPLIT": "1"})
        want = {}
        for limit in (VANILLA, PACK):
            d = build(f"graph{limit}", srcs, {"MCAML_CHAIN_LIMIT": str(limit)})
            for algo in ("bfs", "dfs", "dijkstra", "prim", "kruskal", "ek"):
                if algo not in want:
                    want[algo] = graph_state(
                        drive(f"graph_ref {algo}", ref,
                              ["graph_spawn", f"{algo}_start"], limit=None)[0])
                w, t, big = drive(f"graph {algo}@{limit}", d,
                                  ["graph_spawn", f"{algo}_start"], limit=limit)
                report(f"graph {algo}@{limit}", t, big)
                check(f"graph {algo}@{limit}", graph_state(w) == want[algo],
                      "end state differs from the unguarded reference")
    finally:
        if not fails:
            shutil.rmtree(WORK, ignore_errors=True)
    for f in fails:
        print("FAIL:", f)
    if fails:
        print(f"build outputs kept in {WORK}")
    print("TICKS " + ("PASSED" if not fails else "FAILED")
          + f" (stock vanilla chain limit {VANILLA})")
    return 1 if fails else 0


def generated():
    """(name, source, entry, argument, $ret, $n) — $n counts the
    commands that ran, so a dropped tail shows even if $ret survives."""
    def adds(k):
        return ";\n".join(['    cmd! "scoreboard players add $n vars 1"'] * k)
    yield ("guarded", "let big (x : int) : int =\n  let r = ref 0 in\n"
           "  if x > 0 then (if x > 1 then (\n" + adds(36000) +
           ";\n    r := 1) else r := 2) else r := 3;\n  !r\n",
           "big", 5, 1, 36000)
    lets = "".join(f"  let a{i} = step {'x' if i == 0 else f'a{i-1}'} in\n"
                   for i in range(80))
    yield ("calls", "let step (x : int) : int =\n  if x > 0 then (\n"
           + adds(600) + ";\n    x + 1) else 7\n"
           "let many (x : int) : int =\n" + lets + "  a79 * 2 + a3 + x\n",
           "many", 5, 184, 48000)
    yield ("heavy_loop", "let rec heavy (i : int) (m : int) (acc : int) : int =\n"
           "  if i >= m then acc else (\n" + adds(9000) +
           ";\n    heavy (i + 1) m (acc + i))\n"
           "let hv (m : int) : int = heavy 0 m 0 + 1\n",
           "hv", 9, 37, 81000)


def graph_state(w):
    return json.dumps([{k: w.scores.get(k) for k in ("$graph_done",
                                                     "$graph_flow")},
                       w.viz, w.storage.get("mcaml:heap", {})],
                      sort_keys=True, default=str)


def _wrap(v):
    v &= 0xFFFFFFFF
    return v - (1 << 32) if v >= 1 << 31 else v


if __name__ == "__main__":
    sys.exit(main())
