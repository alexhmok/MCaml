#!/usr/bin/env python3
"""Self-equivalence sweep: prove every supported function equivalent to
itself, which exercises the whole pipeline (parser, model, symbolic
execution, bv_decide) on real compiler output.

  selfcheck.py BUILD_ROOT [--jobs N] [--budget SECS] [--wall SECS]
               [--only BUILD/FN ...] [--out results.json]

BUILD_ROOT holds one build directory per program (e.g. from
verify/work/build_all.sh). Functions outside the supported subset are
counted, not checked. Prints a summary by verdict; writes every result as
JSON to --out (default verify/work/selfcheck.json).
"""
import argparse
import collections
import concurrent.futures as cf
import json
import os
import subprocess
import sys
import tempfile

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
import mcequiv  # noqa: E402

MCVERIFY = mcequiv.MCVERIFY


def supported(d, fn):
    r = subprocess.run([MCVERIFY, "slots", d, fn], capture_output=True, text=True)
    return r.returncode == 0, r.stdout.strip()


def one(d, fn, budget, wall, empty):
    try:
        r = mcequiv.check(d, empty, fn, budget, wall=wall)
    except Exception as e:  # noqa: BLE001
        r = {"verdict": "error", "reason": repr(e)}
    return r


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("root")
    ap.add_argument("--jobs", type=int, default=6)
    ap.add_argument("--budget", type=int, default=60)
    ap.add_argument("--wall", type=int, default=600)
    ap.add_argument("--only", nargs="*")
    ap.add_argument("--out", default=os.path.join(HERE, "work", "selfcheck.json"))
    a = ap.parse_args()
    # Prove identical recursive bodies with the tactic, not `rfl`: every
    # body is identical in a self-check (see Main.cmdGen).
    os.environ["MCF_NO_RFL"] = "1"
    empty = tempfile.mkdtemp(prefix="selfcheck_empty_")
    todo, unsup = [], 0
    for b in sorted(os.listdir(a.root)):
        d = os.path.join(a.root, b)
        for f in sorted(os.listdir(d)):
            if not f.endswith(".mcfunction"):
                continue
            fn = f[:-len(".mcfunction")]
            if a.only and f"{b}/{fn}" not in a.only:
                continue
            ok, _ = supported(d, fn)
            if ok:
                todo.append((b, d, fn))
            else:
                unsup += 1
    print(f"{len(todo)} supported, {unsup} unsupported; checking with {a.jobs} jobs",
          flush=True)
    results = {}
    counts = collections.Counter()
    with cf.ThreadPoolExecutor(a.jobs) as ex:
        futs = {ex.submit(one, d, fn, a.budget, a.wall, empty): (b, fn) for b, d, fn in todo}
        for i, fu in enumerate(cf.as_completed(futs), 1):
            b, fn = futs[fu]
            r = fu.result()
            results[f"{b}/{fn}"] = r
            counts[r["verdict"]] += 1
            if r["verdict"] != "proved":
                print(f"[{i}/{len(todo)}] {b}/{fn}: {r['verdict']} "
                      f"{r.get('seconds', '-')}s {str(r.get('reason', ''))[:200]}", flush=True)
            elif i % 25 == 0:
                print(f"[{i}/{len(todo)}] {dict(counts)}", flush=True)
    json.dump(results, open(a.out, "w"), indent=1, sort_keys=True)
    secs = sorted((r.get("seconds", 0), k) for k, r in results.items() if r["verdict"] == "proved")
    print(f"\nsummary: {dict(counts)}; unsupported {unsup}")
    if secs:
        print(f"proof time: median {secs[len(secs)//2][0]}s, max {secs[-1][0]}s ({secs[-1][1]})")
    return 0 if counts["proved"] == len(todo) else 1


if __name__ == "__main__":
    sys.exit(main())
