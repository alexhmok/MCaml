#!/usr/bin/env python3
"""Build a program with verified rewrites of its generated files.

  accept.py PROG.mcaml REWRITES_DIR -o OUT [--budget SECS] [--trials N] [--extra N]

REWRITES_DIR holds replacements for some of the program's generated files,
as compiled with MCAML_NO_TICK_SPLIT=1 MCAML_NO_TICK_GUARD=1. It may
also hold new private files, named <generated file>__<name>, that the
replacements call, and closed forms of loops (<generated file>.sum) and hints
for the proof (`#!` lines): see README.md. Each step must
pass, or nothing is written to OUT and the exit status is 1:

  1. every replaced file, checked as a function of its own, is `proved` by
     mcequiv.py (a proof about a function covers every state its callers can
     be in, and the side conditions of Mcf/Scan.lean cover what callers
     assume about registers), and is not costlier (at most --extra commands
     more on any sampled input, default 4, and fewer in all);
  2. the program is recompiled with MCAML_REWRITES, so tick splitting and
     the scheduler see the rewritten code (checkpoints and prices are not
     covered by the proof);
  3. that final build and the ordinary one agree in sim.py, scheduled ticks
     included, on random arguments, from every replaced function a player
     can call and every top-level caller of a replaced file. Runs that do
     not finish (a main loop) are compared over their first iterations.

Other MCAML_* variables apply to every compile.
"""
import argparse
import copy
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
import endless  # noqa: E402
import mcequiv  # noqa: E402
sim = diff_sim.sim

MCAML = os.environ.get("MCAML_BIN", os.path.join(REPO, "_build", "default", "src", "main.exe"))
# Scheduler and scratch state: differs between two correct builds.
INTERNAL = re.compile(r"\$(r\d+|busy|budget\w*|arr_result|arr_set_val|fmul_t|code|"
                      r"apply_arg_\d+)$|param_\d+$")
INTERNAL_STORAGE = ("mcaml:sched", "mcaml:tmp", "mcaml:stk")
HELPER = re.compile(r"_call\d+$|__(body|arm\d+)$|_(get|set)$|^(apply|cons_|obj_|region_|__)")


def compile_to(prog, out, **env):
    r = subprocess.run([MCAML, prog, "-o", out], capture_output=True, text=True,
                       env=dict(os.environ, **env))
    if r.returncode != 0:
        raise SystemExit(f"compile failed: {(r.stderr or r.stdout).strip()}")


MAX_COMMANDS = 2_000_000  # of one run in step 3
LOOKAHEAD = 64  # reference points a candidate may skip at once (unrolling)


def view(w):
    """The observable part of a world, without the output."""
    return ({k: v for k, v in w.scores.items() if not INTERNAL.match(k)
             and (v != 0 or not k.startswith("$"))},
            {k: copy.deepcopy(v) for k, v in w.storage.items() if k not in INTERNAL_STORAGE and v})


def run_final(d, fn, args, loops=(), most=20_000):
    """Run `fn` and every tick it schedules: (the observable result, the
    points it passed, see endless.py), or None if the game would cut it off.
    The result is None for a run stopped after `most` points or MAX_COMMANDS."""
    sim.DIR = d
    w = sim.World(chain_limit=65536)
    w.scores["$c256"] = 256
    if os.path.exists(os.path.join(d, "__globals_init.mcfunction")):
        sim.run_function(w, "__globals_init")
    for i, a in enumerate(args):
        w.scores[f"param_{i}"] = a
    done = True
    with endless.Points(loops, most, lambda w: (*view(w), len(w.say))) as p:
        try:
            sim.run_function(w, fn)
            while w.scheduled and done:
                todo, w.scheduled = list(dict.fromkeys(w.scheduled)), []
                for t in todo:
                    sim.run_function(w, t)
                done = p.past + w.chain_count < MAX_COMMANDS
        except endless.Stop:
            done = False
        except RecursionError:
            return None
    if w.chain_aborts:
        return None
    return (*view(w), w.say) if done else None, p.points, w.say


def same_so_far(a, b):
    """Compare two runs that were stopped: every point of `b` must be one of
    `a`, in order, as far as `a` got, and the output must agree. Returns
    (whether they agree, number of points compared)."""
    n = min(len(a[2]), len(b[2]))
    if a[2][:n] != b[2][:n]:
        return False, 0
    pairs = endless.match(a[1], b[1])
    seen = {j for _, j in pairs}
    first = next((j for j in range(len(b[1])) if j not in seen), None)
    if first is not None:
        # `b` may only leave `a`'s points where these end.
        at = max((i for i, j in pairs if j < first), default=-1)
        if at + 1 + LOOKAHEAD < len(a[1]) or any(j > first for j in seen):
            return False, len(pairs)
    return True, len(pairs)


def accept(prog, rewrites, out, budget=10, trials=20, extra=4):
    names = sorted(f[:-len(".mcfunction")] for f in os.listdir(rewrites)
                   if f.endswith(".mcfunction"))
    if not names:
        return {"accepted": False, "reason": "no .mcfunction files in the rewrites directory"}
    tmp = tempfile.mkdtemp(prefix="accept_")
    ref, plain, final = (os.path.join(tmp, x) for x in ("ref", "plain", "final"))
    try:
        compile_to(prog, ref, MCAML_NO_TICK_SPLIT="1", MCAML_NO_TICK_GUARD="1", MCAML_REWRITES="")
        res = {"accepted": False, "functions": {}}
        new = {f for f in names if not os.path.exists(os.path.join(ref, f + ".mcfunction"))}
        names = [f for f in names if f not in new]
        # A new file is part of the proof of each file that calls it.
        used = {g for f in names for g in mcequiv.reachable([rewrites, ref], f)}
        if new - used:
            return dict(res, reason="neither generated by the program nor called by a rewrite: "
                                    + ", ".join(sorted(new - used)))
        for f in names:
            r = mcequiv.check(ref, rewrites, f, budget, shortcuts=True)
            r = mcequiv.cost_gate(ref, rewrites, f, r, extra=extra)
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
        runs = unfinished = 0
        loops = endless.on_cycle(ref, fns)
        for f in entries:
            for i in range(trials):
                args = [rng.randint(-3, 12) if i % 2 else rng.randint(-40, 400) for _ in range(6)]
                a = run_final(plain, f, args, loops)
                if a is None:
                    continue
                b = run_final(final, f, args, loops)
                if b is None:
                    ok = False  # the game would cut the rewritten program off
                elif a[0] is None and b[0] is None:
                    if len(a[1]) <= LOOKAHEAD:
                        continue  # too few points to tell anything
                    ok, points = same_so_far(a, b)
                    if ok and points < 10:
                        continue
                    unfinished += 1
                elif a[0] is None:
                    continue  # (the reference may just be longer than MAX_COMMANDS)
                else:
                    ok = a[0] == b[0]
                runs += 1
                if not ok:
                    return dict(res, reason=f"the final builds differ: {f}{tuple(args)}",
                                plain=a[0], final=b and b[0])
        if not runs:
            return dict(res, reason="the final build could not be compared on any run from "
                                    f"{entries or 'any entry point'}")
        res.update(accepted=True, entries=entries, final_runs=runs, endless_runs=unfinished)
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
    ap.add_argument("--extra", type=int, default=4)
    a = ap.parse_args()
    r = accept(a.prog, a.rewrites, a.out, a.budget, a.trials, a.extra)
    print(json.dumps(r, indent=2, default=str))
    return 0 if r["accepted"] else 1


if __name__ == "__main__":
    sys.exit(main())
