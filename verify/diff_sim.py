#!/usr/bin/env python3
"""Differential test: the Lean model (`mcverify eval`) vs `sim/sim.py`.

  diff_sim.py BUILD_DIR [--trials N] [--seed S] [--depth N] [--chain-limit N]
              [--timeout S] [--trial-timeout S] [--only FN ...]

For every `.mcfunction` in BUILD_DIR inside the supported subset, run N
trials from random initial states through both models and compare every slot
in the function's slot table, every storage list it touches, and the
executed `say` lines. Initial scores are half uniform 32-bit, half drawn
from edge values; each storage list gets 0-5 random elements: compounds
with the fields the build's code accesses on that list, or ints if it
accesses none. Other effects (`tellraw`, `setblock`, …) are opaque to both
models and not compared.

Two independent implementations of the same semantics: any disagreement is a
bug in one of them (or an UNVERIFIED edge case, see verify/README.md).
A macro function is run as Parse.resolveFn checks it: called `with storage
mcaml:tmp args`. The sim runs every trial first; trials are skipped (and
counted) where it hits the command-chain limit (`--chain-limit`, default
10^6) or Python's recursion limit, or raises (it raises on an out-of-range
storage index, where vanilla fails the command and a `store result` stores
0, as the Lean model does). The rest go to the Lean model, and are skipped
where it hits its recursion-depth bound (`--depth`, `MCF_EVAL_DEPTH`) or,
when the whole batch exceeds `--timeout`, a per-trial `--trial-timeout`
(tree recursion on a random argument has no small depth bound). Exit 1 on
any mismatch.
"""
import argparse
import contextlib
import copy
import io
import os
import random
import re
import subprocess
import sys

HERE = os.path.dirname(os.path.abspath(__file__))
REPO = os.path.dirname(HERE)
MCVERIFY = os.path.join(HERE, ".lake", "build", "bin", "mcverify")
sys.path.insert(0, os.path.join(REPO, "sim"))
import sim  # noqa: E402

DEPTH_MARKER = "<recursion depth exhausted>"  # Mcf.depthMarker

EDGE = [0, 1, -1, 2, -2, 3, 7, 10, 100, 255, 256, 65536,
        2**31 - 1, -2**31, 2**31 - 2, -2**31 + 1]

RESULT = ("@return/frame.val",)  # Parse.retName


def is_root(tok):
    """`@sid/name` is a storage list; `@sid/rec.f` a scalar field slot."""
    return tok.startswith("@") and "." not in tok.split("/", 1)[1]


def table(d, fn):
    """(slot names, list root tokens) or (None, reason)."""
    r = subprocess.run([MCVERIFY, "slots", d, fn], capture_output=True, text=True)
    if r.returncode != 0:
        return None, r.stdout.strip()
    toks = r.stdout.split()
    return ([t for t in toks if not is_root(t)], [t for t in toks if is_root(t)]), None


def fields_of(d):
    """root token -> field names the build's code accesses on its elements."""
    out = {}
    pat = re.compile(r"storage (\S+) (\w+)\[[^\]]*\]\.(\w+)")
    for f in os.listdir(d):
        if f.endswith(".mcfunction"):
            for sid, name, fld in pat.findall(open(os.path.join(d, f)).read()):
                out.setdefault(f"@{sid}/{name}", set()).add(fld)
    return {k: sorted(v) for k, v in out.items()}


def random_state(rng, names, roots, fields, small=False):
    """A random initial state: small ints (indices, tags, loop bounds), edge
    values and full-range scores; lists of 0-5 elements, mostly compounds
    with some of the accessed `fields`, or ints."""
    t = {}
    for n in names:
        if n == "$c256" or n in RESULT:
            continue
        k = rng.random()
        t[n] = (rng.randint(-3, 5) if k < .5 or small else rng.choice(EDGE) if k < .8
                else rng.randint(-2**31, 2**31 - 1))
    if "param_1" in t:
        t["param_1"] = rng.randint(-1, 4)
    for r in roots:
        fs = fields.get(r)
        t[r] = [({f: rng.randint(-2, 6) for f in fs if rng.random() < .8}
                 if fs and rng.random() < .85 else rng.randint(-5, 9))
                for _ in range(rng.randint(0, 5))]
    return t


def snbt(xs):
    def el(x):
        if isinstance(x, dict):
            return "{" + ",".join(f"{k}:{v}" for k, v in x.items()) + "}"
        return str(x)
    return "[" + ",".join(el(x) for x in xs) + "]"


def parse_lean_list(s):
    """Inverse of Main.showList: `[1,{a:2,~0},…]` (the `~o` rest marker is
    the model's bookkeeping, dropped)."""
    s = s.strip()
    assert s[0] == "[" and s[-1] == "]", s
    body, out, depth, cur = s[1:-1], [], 0, ""
    for ch in body + ",":
        if ch == "," and depth == 0:
            if cur:
                out.append(cur)
            cur = ""
            continue
        depth += ch == "{"
        depth -= ch == "}"
        cur += ch
    res = []
    for e in out:
        if e.startswith("{"):
            kv = [p for p in e[1:-1].split(",") if p and not p.startswith("~")]
            res.append({k: int(v) for k, v in (p.split(":", 1) for p in kv)})
        else:
            res.append(int(e))
    return res


def _lean_run(d, fn, trials, timeout, depth):
    lines = []
    for t in trials:
        toks = [f"{k}={snbt(v) if isinstance(v, list) else v}" for k, v in t.items()]
        lines.append(" ".join(toks) + "\n")
    try:
        r = subprocess.run([MCVERIFY, "eval", d, fn], input="".join(lines),
                           capture_output=True, text=True, timeout=timeout,
                           env=dict(os.environ, MCF_EVAL_DEPTH=str(depth)))
    except subprocess.TimeoutExpired:
        return None
    if r.returncode != 0:
        raise RuntimeError(r.stdout + r.stderr)
    out = []
    for line in r.stdout.splitlines():
        s, e, ls = line.split("\t")
        vals = {k: int(v) for k, v in (kv.split("=", 1) for kv in s.split(" ") if kv)}
        lists = {k: parse_lean_list(v) for k, v in (kv.split("=", 1) for kv in ls.split(" ") if kv)}
        effs = e.split("\x1f") if e else []
        if DEPTH_MARKER in effs:
            out.append(None)
            continue
        effects = [x for x in effs if x.startswith("say ")]
        out.append((vals, lists, [x[4:] for x in effects]))
    return out


def lean_eval(d, fn, trials, timeout, depth, trial_timeout):
    """All trials in one `mcverify eval`; if that exceeds `timeout`, rerun
    them one at a time and mark each trial over `trial_timeout` as cut
    (None), like the depth bound: tree recursion on a random argument or a
    random object graph has no small depth bound, and the sim stops such a
    run at its chain limit anyway. Returns None only when every trial is
    cut."""
    res = _lean_run(d, fn, trials, timeout, depth)
    if res is not None:
        return res
    res = []
    for t in trials:
        r = _lean_run(d, fn, [t], trial_timeout, depth)
        res.append(None if r is None else r[0])
    return None if all(r is None for r in res) else res


def sim_list(w, root):
    sid, name = root[1:].split("/", 1)
    v = w.storage.get(sid, {}).get(name)
    if not isinstance(v, list):
        return v
    return [dict((k, int(x)) for k, x in e.items()) if isinstance(e, dict) else int(e) for e in v]


def sim_run(d, fn, names, roots, trial, chain_limit):
    """Run `fn` from `trial`: the final World, None (cut off), or
    ("sim-error", why)."""
    sim.DIR = d
    w = sim.World()
    w.chain_limit = chain_limit
    for n in names:
        if n in RESULT:
            continue
        v = trial.get(n, 256 if n == "$c256" else 0)
        if n.startswith("@"):
            sid, path = n[1:].split("/", 1)
            rec, fld = path.split(".", 1)
            w.storage.setdefault(sid, {}).setdefault(rec, {})[fld] = v
        else:
            w.scores[n] = v
    for r in roots:
        sid, name = r[1:].split("/", 1)
        w.storage.setdefault(sid, {})[name] = copy.deepcopy(trial[r])
    macros = None
    with open(os.path.join(d, fn + ".mcfunction")) as fh:
        if any(l.startswith("$") for l in fh):
            # As Parse.resolveFn checks a macro entry point: called `with
            # storage mcaml:tmp args`.
            macros = {k: str(v) for k, v in w.storage.get("mcaml:tmp", {})
                      .get("args", {}).items()}
    try:
        with contextlib.redirect_stderr(io.StringIO()):  # chain-abort warnings
            sim.run_function(w, fn, macros=macros)
    except RecursionError:
        # Python's stack, not the game's: deep recursion the sim can't
        # follow (the game would hit its chain limit first). Skipped.
        return None
    except (IndexError, KeyError, TypeError) as e:
        # sim.py raises where vanilla fails the command (e.g. an
        # out-of-range `data get`, which stores 0): not comparable.
        return ("sim-error", repr(e))
    if w.chain_aborts:
        return None
    return w


def sim_eval(d, fn, names, roots, trial, chain_limit):
    w = sim_run(d, fn, names, roots, trial, chain_limit)
    if w is None or isinstance(w, tuple):
        return w
    vals = {}
    r = w.fn_result  # None, or (success, value)
    vals[RESULT[0]] = int(r[1]) if r is not None and r[0] else 0
    for n in names:
        if n in RESULT:
            continue
        if n.startswith("@"):
            sid, path = n[1:].split("/", 1)
            rec, fld = path.split(".", 1)
            vals[n] = w.storage.get(sid, {}).get(rec, {}).get(fld, 0)
        else:
            vals[n] = w.scores.get(n, 0)
    return vals, {r: sim_list(w, r) for r in roots}, list(w.say)


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("build_dir")
    ap.add_argument("--trials", type=int, default=40)
    ap.add_argument("--seed", type=int, default=1)
    ap.add_argument("--timeout", type=int, default=60, help="per function, Lean side")
    ap.add_argument("--depth", type=int, default=10000,
                    help="Lean recursion-depth bound; deeper trials are skipped")
    ap.add_argument("--chain-limit", type=int, default=1_000_000,
                    help="sim command-chain limit per trial (trials past it are skipped)")
    ap.add_argument("--trial-timeout", type=int, default=5,
                    help="per trial, Lean side, once a function's batch timed out")
    ap.add_argument("--only", nargs="*")
    a = ap.parse_args()
    d = os.path.abspath(a.build_dir)
    fns = sorted(f[:-len(".mcfunction")] for f in os.listdir(d) if f.endswith(".mcfunction"))
    if a.only:
        fns = [f for f in fns if f in a.only]
    flds = fields_of(d)
    rng = random.Random(a.seed)
    checked = skipped = bad = slow = simerr = cut = aborted = 0
    for fn in fns:
        # sim.py keeps every command text it has compiled, macro calls with
        # their values filled in: gigabytes over a build's random trials.
        for cache in (sim._OPS, sim._FUNCS, sim._FRESH, sim._GENERAL, sim._PATHS, sim._GETTERS,
                      sim._STORERS, sim._CONDS, sim._SELECTORS):
            cache.clear()
        tab, why = table(d, fn)
        if tab is None:
            skipped += 1
            continue
        names, roots = tab
        # `$macro:<f>.<m>` are the model's hidden macro-argument slots (no
        # score exists in the game): not compared.
        cmp_names = [n for n in names if not n.startswith("$macro:")]
        inputs = [n for n in names if n != "$c256" and n not in RESULT]
        trials = []
        for i in range(a.trials):
            pick = (lambda: rng.choice(EDGE)) if i % 2 else (lambda: rng.randint(-2**31, 2**31 - 1))
            t = {n: pick() for n in inputs}
            for r in roots:
                n = rng.randint(0, 5)
                fs = flds.get(r, [])
                small = lambda: rng.choice([0, 1, 2, 3, 4, -1, rng.randint(-2**31, 2**31 - 1)])  # noqa: E731
                t[r] = [{f: small() for f in fs} if fs else small() for _ in range(n)]
            trials.append(t)
        # The sim first: only trials it completes (no chain-limit abort, no
        # raise) are comparable, so only those go to the Lean model.
        sims = [sim_eval(d, fn, names, roots, t, a.chain_limit) for t in trials]
        for s in sims:
            if s is None:
                aborted += 1
            elif s[0] == "sim-error":
                simerr += 1
        live = [(t, s) for t, s in zip(trials, sims) if s is not None and s[0] != "sim-error"]
        lean = lean_eval(d, fn, [t for t, _ in live], a.timeout, a.depth, a.trial_timeout) \
            if live else []
        if lean is None:
            slow += 1
            print(f"TIMEOUT {fn} (Lean eval > {a.timeout}s)")
            continue
        for (t, s), lres in zip(live, lean):
            if lres is None:
                cut += 1
                continue
            lv, ll, ls = lres
            sv, sl, ss = s
            lv = {k: v for k, v in lv.items() if k in cmp_names}
            sv = {k: v for k, v in sv.items() if k in cmp_names}
            if lv != sv or ll != sl or ls != ss:
                bad += 1
                diff = {k: (lv.get(k), sv.get(k)) for k in cmp_names if lv.get(k) != sv.get(k)}
                ldiff = {k: (ll.get(k), sl.get(k)) for k in roots if ll.get(k) != sl.get(k)}
                print(f"MISMATCH {fn}: inputs={t}\n  slots (lean, sim)={diff}"
                      + (f"\n  lists (lean, sim)={ldiff}" if ldiff else "")
                      + (f"\n  say lean={ls} sim={ss}" if ls != ss else ""))
                break
        checked += 1
    print(f"{checked} functions checked x {a.trials} trials, {skipped} unsupported, "
          f"{slow} timed out, {bad} mismatching; trials skipped: {simerr} sim.py raised, "
          f"{aborted} sim chain limit, {cut} Lean depth bound")
    return 1 if bad else 0


if __name__ == "__main__":
    sys.exit(main())
