#!/usr/bin/env python3
"""Self-equivalence sweep: prove every supported function equivalent to
itself, which exercises the whole pipeline (parser, model, symbolic
execution, bv_decide) on real compiler output.

  selfcheck.py BUILD_ROOT [--jobs N] [--mem MB] [--budget SECS] [--wall SECS]
               [--only BUILD/FN ...] [--out results.json]

BUILD_ROOT holds one build directory per program (e.g. from
verify/work/build_all.sh). Functions outside the supported subset are
counted, not checked. Prints a summary by verdict; writes every result as
JSON to --out (default verify/work/selfcheck.json).

Scheduling: up to --jobs checks (default: CPU count) run at once, gated by
memory. Each check's peak memory is estimated from the number of lines its
function reaches (`est_mb`, measured on the canary builds); checks start
largest first while their estimates fit in --mem (default: 3/4 of physical
memory), and one whose estimate exceeds --mem runs alone. Too many large
Lean processes at once swap, and their timeouts are then the machine's.
"""
import argparse
import collections
import concurrent.futures as cf
import json
import os
import subprocess
import sys
import tempfile
import threading

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
import mcequiv  # noqa: E402

MCVERIFY = mcequiv.MCVERIFY


def supported(d, fn):
    r = subprocess.run([MCVERIFY, "slots", d, fn], capture_output=True, text=True)
    return r.returncode == 0, r.stdout.strip()


def est_mb(lines):
    """Peak memory (MB) of one check, from the lines its function reaches.
    Measured (peak footprint of the Lean process, 2026-12-15): 270 MB at
    ~100 lines, 1350 at 411, 2970 at 713, 4300 at 1317, 9900 at 2089
    (suite/run_all, more than an 8 GB machine: it swaps even alone)."""
    if lines < 200:
        return 400
    return int(400 + 3.5 * lines)


class MemGate:
    """A counting semaphore over megabytes; a request larger than the whole
    budget waits for all of it (runs alone)."""

    def __init__(self, budget):
        self.budget = budget
        self.free = budget
        self.cv = threading.Condition()

    def acquire(self, mb):
        mb = min(mb, self.budget)
        with self.cv:
            self.cv.wait_for(lambda: self.free >= mb)
            self.free -= mb
        return mb

    def release(self, mb):
        with self.cv:
            self.free += mb
            self.cv.notify_all()


def phys_mb():
    try:
        return os.sysconf("SC_PAGE_SIZE") * os.sysconf("SC_PHYS_PAGES") // 2**20
    except (ValueError, OSError):
        return 8192


def one(d, fn, budget, wall, empty):
    try:
        r = mcequiv.check(d, empty, fn, budget, wall=wall)
    except Exception as e:  # noqa: BLE001
        r = {"verdict": "error", "reason": repr(e)}
    return r


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("root")
    ap.add_argument("--jobs", type=int, default=os.cpu_count() or 2)
    ap.add_argument("--mem", type=int, default=phys_mb() * 3 // 4)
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
                lines = sum(x.count(b"\n") for x in mcequiv.reachable([d], fn).values() if x)
                todo.append((b, d, fn, est_mb(lines)))
            else:
                unsup += 1
    print(f"{len(todo)} supported, {unsup} unsupported; checking with up to {a.jobs} jobs "
          f"in {a.mem} MB", flush=True)
    todo.sort(key=lambda t: -t[3])
    gate = MemGate(a.mem)

    def gated(d, fn, mb):
        got = gate.acquire(mb)
        try:
            return one(d, fn, a.budget, a.wall, empty)
        finally:
            gate.release(got)

    results = {}
    counts = collections.Counter()
    with cf.ThreadPoolExecutor(a.jobs) as ex:
        futs = {ex.submit(gated, d, fn, mb): (b, fn) for b, d, fn, mb in todo}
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
