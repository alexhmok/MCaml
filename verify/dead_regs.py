#!/usr/bin/env python3
"""Test the convention the checker trusts: the scratch slots a function may
write are dead when it returns (`Scan.obsSlots`).

  dead_regs.py BUILD_ROOT [--trials N] [--control]

Runs every top-level function of every build in sim.py twice: as is, and
with every slot that `mcverify scan` calls dead set to garbage after EVERY
call to a function that may write it. Both runs must agree on all other
scores, on storage, output and return value. A difference is a program that
reads a slot after the call that was supposed to kill it: a rewrite of the
callee could then be `proved` and still break the caller.

`--control` also scrambles the registers of functions that share their
caller's frame (`_call<N>`, `__arm<N>`), which are results: it must find
differences, and exits 1 if it finds none.
"""
import argparse
import collections
import contextlib
import io
import os
import random
import re
import subprocess
import sys
import threading

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
import diff_sim  # noqa: E402
import mcequiv  # noqa: E402
sim = diff_sim.sim


def dead_slots(d, fn, control=False):
    r = subprocess.run([mcequiv.MCVERIFY, "scan", d, fn], capture_output=True, text=True)
    for line in r.stdout.splitlines():
        if control and line.startswith("writes: "):
            return [k for k in line.split()[1:] if re.fullmatch(r"\$r\d+", k)]
        if not control and line.startswith("dead: "):
            return line.split()[1:]
    return []


def run(d, fn, args, dead, seed, limit):
    """Final observable state; with `dead`, scrambling after every call."""
    rng = random.Random(seed)
    real = sim.run_function
    kills = collections.Counter()

    def scrambling(world, name, depth=0, macros=None):
        real(world, name, depth, macros)
        if depth:
            for k in dead.get(name, ()):
                kills[name] += 1
                world.scores[k] = rng.choice([0, 1, -1, 2, rng.randint(-2**31, 2**31 - 1)])
    sim.DIR = d
    w = sim.World(chain_limit=limit)
    w.scores["$c256"] = 256
    try:
        with contextlib.redirect_stderr(io.StringIO()):
            if os.path.exists(os.path.join(d, "__globals_init.mcfunction")):
                sim.run_function(w, "__globals_init")
            for i, a in enumerate(args):
                w.scores[f"param_{i}"] = a
            if dead:
                sim.run_function = scrambling
            sim.run_function(w, fn)
    except RecursionError:
        return None, kills
    finally:
        sim.run_function = real
    if w.chain_aborts:
        return None, kills
    scratch = set().union(*dead.values()) if dead else set()
    return ({k: v for k, v in w.scores.items() if k not in scratch}, w.storage, list(w.say),
            w.fn_result), kills


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("root")
    ap.add_argument("--trials", type=int, default=6)
    ap.add_argument("--limit", type=int, default=400_000)
    ap.add_argument("--control", action="store_true")
    a = ap.parse_args()
    bad = done = skipped = 0
    kills = collections.Counter()
    for b in sorted(os.listdir(a.root)):
        d = os.path.join(a.root, b)
        fns = sorted(f[:-11] for f in os.listdir(d) if f.endswith(".mcfunction"))
        dead = {f: dead_slots(d, f, a.control) for f in fns}
        called = {g for f in fns for g in mcequiv.reachable([d], f) if g != f}
        rng = random.Random(b)
        for fn in fns:
            if fn in called or fn == "__globals_init":
                continue
            for t in range(a.trials):
                args = [rng.randint(-2, 9) for _ in range(8)]
                x, _ = run(d, fn, args, {}, 0, a.limit)
                if x is None:
                    skipped += 1
                    continue
                y, k = run(d, fn, args, dead, t, a.limit)
                kills.update({(b, g): n for g, n in k.items()})
                scratch = set().union(*dead.values())
                x = ({k: v for k, v in x[0].items() if k not in scratch},) + x[1:]
                done += 1
                if x != y:
                    bad += 1
                    diff = "does not finish" if y is None else [
                        (k, x[0].get(k), y[0].get(k)) for k in sorted(set(x[0]) | set(y[0]))
                        if x[0].get(k) != y[0].get(k)][:5]
                    print(f"DIFF {b}/{fn}{tuple(args)}: {diff}", flush=True)
                    break
        print(f"{b}: {len(fns)} functions; runs so far {done}, skipped {skipped}, bad {bad}",
              flush=True)
    print(f"dead_regs: {done} runs, {skipped} skipped, {bad} bad; {sum(kills.values())} slots "
          f"scrambled after calls to {len(kills)} functions")
    return int(not bad if a.control else bad > 0)


if __name__ == "__main__":
    # The scrambling wrapper doubles the Python stack of deep recursion.
    sys.setrecursionlimit(200_000)
    threading.stack_size(512 * 2**20)
    rc = []
    t = threading.Thread(target=lambda: rc.append(main()))
    t.start()
    t.join()
    sys.exit(rc[0] if rc else 2)
