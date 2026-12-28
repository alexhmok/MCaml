#!/usr/bin/env python3
"""Build a program with verified rewrites of its generated files.

  accept.py PROG.mcaml REWRITES_DIR -o OUT [--budget SECS] [--trials N]

REWRITES_DIR holds replacements for some of the program's generated files,
as compiled with MCAML_NO_TICK_SPLIT=1 MCAML_NO_TICK_GUARD=1. Each step must
pass, or nothing is written to OUT and the exit status is 1:

  1. every replaced file, checked as a function of its own, is `proved` by
     mcequiv.py (a proof about a function covers every state its callers can
     be in, and the side conditions of Mcf/Scan.lean cover what callers
     assume about registers), and is not costlier;
  2. the program is recompiled with MCAML_REWRITES, so tick splitting and
     the scheduler see the rewritten code (checkpoints and prices are not
     covered by the proof);
  3. that final build and the ordinary one agree in sim.py, scheduled ticks
     included, on random arguments, from every replaced function a player
     can call and every top-level caller of a replaced file.

Other MCAML_* variables apply to every compile.
"""
import argparse
import json
import os
import random
import re
import shutil
import subprocess
import sys
import tempfile

HERE = os.path.dirname(os.path.abspath(__file__))
REPO = os.path.dirname(HERE)
sys.path.insert(0, HERE)
import diff_sim  # noqa: E402
import mcequiv  # noqa: E402
sim = diff_sim.sim

MCAML = os.environ.get("MCAML_BIN", os.path.join(REPO, "_build", "default", "src", "main.exe"))
# Scheduler and scratch state: differs between two correct builds.
INTERNAL = re.compile(r"\$(r\d+|busy|budget\w*|tick_iters_\w+|arr_result|arr_set_val|fmul_t|code|"
                      r"apply_arg_\d+)$|param_\d+$")
INTERNAL_STORAGE = ("mcaml:sched", "mcaml:tmp", "mcaml:stk")
HELPER = re.compile(r"_call\d+$|__(body|arm\d+)$|_(get|set)$|^(apply|cons_|obj_|region_|__)")


def compile_to(prog, out, **env):
    r = subprocess.run([MCAML, prog, "-o", out], capture_output=True, text=True,
                       env=dict(os.environ, **env))
    if r.returncode != 0:
        raise SystemExit(f"compile failed: {(r.stderr or r.stdout).strip()}")


def run_final(d, fn, args, max_ticks=20000):
    """Run `fn` and every tick it schedules; the observable result, or None
    if it does not finish."""
    sim.DIR = d
    w = sim.World(chain_limit=65536)
    w.scores["$c256"] = 256
    if os.path.exists(os.path.join(d, "__globals_init.mcfunction")):
        sim.run_function(w, "__globals_init")
    for i, a in enumerate(args):
        w.scores[f"param_{i}"] = a
    try:
        sim.run_function(w, fn)
        ticks = 0
        while w.scheduled:
            todo, w.scheduled = list(dict.fromkeys(w.scheduled)), []
            for t in todo:
                sim.run_function(w, t)
            ticks += 1
            if ticks > max_ticks:
                return None
    except RecursionError:
        return None
    if w.chain_aborts:
        return None
    return {"scores": {k: v for k, v in w.scores.items() if not INTERNAL.match(k) and v != 0},
            "storage": {k: v for k, v in w.storage.items() if k not in INTERNAL_STORAGE and v},
            "say": list(w.say)}


def accept(prog, rewrites, out, budget=10, trials=20):
    names = sorted(f[:-len(".mcfunction")] for f in os.listdir(rewrites)
                   if f.endswith(".mcfunction"))
    if not names:
        return {"accepted": False, "reason": "no .mcfunction files in the rewrites directory"}
    tmp = tempfile.mkdtemp(prefix="accept_")
    ref, plain, final = (os.path.join(tmp, x) for x in ("ref", "plain", "final"))
    try:
        compile_to(prog, ref, MCAML_NO_TICK_SPLIT="1", MCAML_NO_TICK_GUARD="1", MCAML_REWRITES="")
        res = {"accepted": False, "functions": {}}
        for f in names:
            if not os.path.exists(os.path.join(ref, f + ".mcfunction")):
                return dict(res, reason=f"the program has no generated file '{f}'")
            r = mcequiv.check(ref, rewrites, f, budget, shortcuts=True)
            r = mcequiv.cost_gate(ref, rewrites, f, r)
            res["functions"][f] = r
            if r["verdict"] != "proved":
                return dict(res, reason=f"{f}: {r['verdict']}")
        compile_to(prog, plain, MCAML_REWRITES="")
        compile_to(prog, final, MCAML_REWRITES=os.path.abspath(rewrites))
        fns = [f[:-len(".mcfunction")] for f in os.listdir(ref) if f.endswith(".mcfunction")]
        reach = {f: mcequiv.reachable([ref], f) for f in fns}
        called = {g for f in fns for g in reach[f] if g != f}
        entries = sorted(f for f in fns if set(names) & set(reach[f]) and not HELPER.search(f)
                         and (f in names or f not in called)
                         and os.path.exists(os.path.join(final, f + ".mcfunction")))
        rng = random.Random(0)
        runs = 0
        for f in entries:
            for i in range(trials):
                args = [rng.randint(-3, 12) if i % 2 else rng.randint(-40, 400) for _ in range(6)]
                a = run_final(plain, f, args)
                if a is None:
                    continue
                b = run_final(final, f, args)
                runs += 1
                if a != b:
                    return dict(res, reason=f"the final builds differ: {f}{tuple(args)}",
                                plain=a, final=b)
        if not runs:
            return dict(res, reason="the final build could not be compared: no run from "
                                    f"{entries or 'any entry point'} finishes")
        res.update(accepted=True, entries=entries, final_runs=runs)
        os.makedirs(out, exist_ok=True)
        for f in os.listdir(final):
            shutil.copy(os.path.join(final, f), out)
        return res
    finally:
        shutil.rmtree(tmp, ignore_errors=True)


def main():
    ap = argparse.ArgumentParser(description=__doc__,
                                 formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("prog")
    ap.add_argument("rewrites")
    ap.add_argument("-o", "--out", required=True)
    ap.add_argument("--budget", type=int, default=10)
    ap.add_argument("--trials", type=int, default=20)
    a = ap.parse_args()
    r = accept(a.prog, a.rewrites, a.out, a.budget, a.trials)
    print(json.dumps(r, indent=2, default=str))
    return 0 if r["accepted"] else 1


if __name__ == "__main__":
    sys.exit(main())
