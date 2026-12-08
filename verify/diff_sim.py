#!/usr/bin/env python3
"""Differential test: the Lean model (`mcverify eval`) vs `sim/sim.py`.

  diff_sim.py BUILD_DIR [--trials N] [--seed S] [--only FN ...]

For every `.mcfunction` in BUILD_DIR whose call graph stays inside the
stage-1 subset, run N trials from random initial scores (half uniform 32-bit,
half drawn from edge values) through both models and compare every slot in
the function's slot table plus the executed `say` lines. Effects other than
`say` (storage writes) are opaque to the Lean model and skipped here.

Two independent implementations of the same semantics: any disagreement is a
bug in one of them (or an UNVERIFIED edge case, see verify/README.md).
Exit 1 on any mismatch.
"""
import argparse
import os
import random
import subprocess
import sys

HERE = os.path.dirname(os.path.abspath(__file__))
REPO = os.path.dirname(HERE)
MCVERIFY = os.path.join(HERE, ".lake", "build", "bin", "mcverify")
sys.path.insert(0, os.path.join(REPO, "sim"))
import sim  # noqa: E402

EDGE = [0, 1, -1, 2, -2, 3, 7, 10, 100, 255, 256, 65536,
        2**31 - 1, -2**31, 2**31 - 2, -2**31 + 1]


def slots(d, fn):
    r = subprocess.run([MCVERIFY, "slots", d, fn], capture_output=True, text=True)
    if r.returncode != 0:
        return None, r.stdout.strip()
    return r.stdout.split(), None


def lean_eval(d, fn, trials):
    inp = "".join(" ".join(f"{k}={v}" for k, v in t.items()) + "\n" for t in trials)
    r = subprocess.run([MCVERIFY, "eval", d, fn], input=inp, capture_output=True, text=True)
    if r.returncode != 0:
        raise RuntimeError(r.stdout + r.stderr)
    out = []
    for line in r.stdout.splitlines():
        s, _, e = line.partition("\t")
        vals = {k: int(v) for k, v in (kv.split("=", 1) for kv in s.split(" ") if kv)}
        effects = [x for x in (e.split("\x1f") if e else []) if x.startswith("say ")]
        out.append((vals, [x[4:] for x in effects]))
    return out


def sim_eval(d, fn, names, trial):
    sim.DIR = d
    w = sim.World()
    for n in names:
        w.scores[n] = trial.get(n, 256 if n == "$c256" else 0)
    sim.run_function(w, fn)
    return {n: w.scores.get(n, 0) for n in names}, list(w.say)


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("build_dir")
    ap.add_argument("--trials", type=int, default=40)
    ap.add_argument("--seed", type=int, default=1)
    ap.add_argument("--only", nargs="*")
    a = ap.parse_args()
    d = os.path.abspath(a.build_dir)
    fns = sorted(f[:-len(".mcfunction")] for f in os.listdir(d) if f.endswith(".mcfunction"))
    if a.only:
        fns = [f for f in fns if f in a.only]
    rng = random.Random(a.seed)
    checked = skipped = bad = 0
    for fn in fns:
        names, why = slots(d, fn)
        if names is None:
            skipped += 1
            continue
        inputs = [n for n in names if n != "$c256"]
        trials = []
        for i in range(a.trials):
            pick = (lambda: rng.choice(EDGE)) if i % 2 else (lambda: rng.randint(-2**31, 2**31 - 1))
            trials.append({n: pick() for n in inputs})
        lean = lean_eval(d, fn, trials)
        for t, (lv, ls) in zip(trials, lean):
            sv, ss = sim_eval(d, fn, names, t)
            if lv != sv or ls != ss:
                bad += 1
                diff = {k: (lv.get(k), sv.get(k)) for k in names if lv.get(k) != sv.get(k)}
                print(f"MISMATCH {fn}: inputs={t}\n  slots (lean, sim)={diff}"
                      + (f"\n  say lean={ls} sim={ss}" if ls != ss else ""))
                break
        checked += 1
    print(f"{checked} functions checked x {a.trials} trials, {skipped} outside stage-1 subset, "
          f"{bad} mismatching")
    return 1 if bad else 0


if __name__ == "__main__":
    sys.exit(main())
