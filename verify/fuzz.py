#!/usr/bin/env python3
"""Fuzzers for the checker itself.

  fuzz.py model [--seed S] [--count N]
      Random programs over every supported command form: the Lean model
      (`mcverify eval`) must agree with sim/sim.py on every slot, list,
      `say` line and return value.

  fuzz.py mutants [--seed S] [--count N] [--jobs J] [--builds ROOT]
      Random small programs (or, with --builds, functions of real compiler
      output) against random mutations of themselves, through the whole
      checker. A `proved` mutant is then attacked in sim.py: many states,
      including ones with scores unset, must give the same observable result,
      and it may only change registers the reference may change. Any
      difference is a SOUNDNESS bug. `error` and `unconfirmed` verdicts are
      reported too (exit 1 on either, or on a soundness bug).

Failing programs are kept under work/fuzz/.
"""
import argparse
import collections
import concurrent.futures as cf
import copy
import json
import os
import random
import re
import shutil
import sys

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
import diff_sim  # noqa: E402
import mcequiv  # noqa: E402

OUT = os.path.join(HERE, "work", "fuzz")
S = "scoreboard players "
SLOTS = ["$r0", "$r1", "$r2", "$ret", "param_0", "param_1", "$ref_a", "$g"]
CONST = [0, 1, -1, 2, 3, 5, 10, -7, 256, 2**31 - 1, -2**31]


class Gen:
    def __init__(self, rng):
        self.r = rng

    def slot(self):
        return self.r.choice(SLOTS)

    def rngspec(self):
        a, b = sorted((self.r.choice(CONST), self.r.choice(CONST)))
        return self.r.choice([f"{a}", f"{a}..", f"..{b}", f"{a}..{b}"])

    def idx(self, macro):
        if macro and self.r.random() < .6:
            return "$(i)"
        return str(self.r.choice([0, 1, 2, 3, -1, -2, -4]))

    def path(self, macro):
        if self.r.random() < .5:
            return f"mcaml:heap a[{self.idx(macro)}]"
        return f"mcaml:objpool cells[{self.idx(macro)}].{self.r.choice(['h', 't'])}"

    def cond(self, macro):
        p = self.r.choice(["if", "unless"])
        k = self.r.random()
        if k < .55:
            return f"{p} score {self.slot()} vars matches {self.rngspec()}"
        if k < .85:
            return (f"{p} score {self.slot()} vars {self.r.choice(['=', '<', '<=', '>', '>='])}"
                    f" {self.slot()} vars")
        return f"{p} data storage {self.path(macro)}"

    def valued(self, macro):
        k = self.r.random()
        v = self.slot()
        if k < .2:
            return S + f"set {v} vars {self.r.choice(CONST)}"
        if k < .3:
            return S + f"{self.r.choice(['add', 'remove'])} {v} vars {abs(self.r.choice(CONST[:-1]))}"
        if k < .75:
            o = self.r.choice(["=", "+=", "-=", "*=", "/=", "%=", "<", ">", "><"])
            return S + f"operation {v} vars {o} {self.slot()} vars"
        if k < .85:
            return S + f"get {v} vars"
        return f"data get storage {self.path(macro)} 1"

    def store(self, macro):
        m = self.r.choice(["result", "success"])
        k = self.r.random()
        if k < .7:
            return f"store {m} score {self.slot()} vars"
        if k < .8:
            return f"store {m} storage mcaml:tmp args.i int 1"
        return f"store {m} storage {self.path(macro)} int 1"

    def lit(self, comp):
        n = lambda: self.r.choice(CONST)  # noqa: E731
        if not comp:
            return str(n())
        return self.r.choice(["{}", f"{{h:{n()}}}", f"{{h:{n()},t:{n()}}}"])

    def cmd(self, macro, calls):
        k = self.r.random()
        if k < .3:
            return self.valued(macro)
        if k < .75:
            subs = [self.cond(macro) for _ in range(self.r.randint(0, 2))]
            stores = self.r.random() < .5
            if stores:
                subs.insert(self.r.randint(0, len(subs)), self.store(macro))
                if self.r.random() < .15:
                    subs.insert(0, self.store(macro))
                if self.r.random() < .35:
                    return "execute " + " ".join(subs) + " " + self.cond(macro)
                t = self.valued(macro)
                if self.r.random() < .2:
                    t = f"execute {self.cond(macro)} run {t}"
            else:
                subs = subs or [self.cond(macro)]
                t = self.tail(macro, calls)
            return "execute " + " ".join(subs) + " run " + t
        return self.tail(macro, calls)

    def tail(self, macro, calls):
        k = self.r.random()
        if k < .2:
            return self.valued(macro)
        if k < .35:
            return f"say {self.r.choice('xyz')}"
        if k < .6 and calls:
            return self.call(calls)
        if k < .7:
            if self.r.random() < .5:
                return f"return {self.r.choice(CONST)}"
            t = self.call(calls) if calls and self.r.random() < .6 else self.valued(macro)
            if self.r.random() < .4:
                t = f"execute {self.cond(macro)} run {t}"
            return "return run " + t
        comp = self.r.random() < .5
        lst = "mcaml:objpool cells" if comp else "mcaml:heap a"
        j = self.r.random()
        if j < .3:
            return (f"data modify storage {lst} set value ["
                    + ",".join(self.lit(comp) for _ in range(self.r.randint(0, 3))) + "]")
        if j < .7:
            return f"data modify storage {lst} append value {self.lit(comp)}"
        return f"data remove storage {lst}[{self.idx(macro)}]"

    def call(self, calls):
        c = self.r.choice(calls)
        return f"function mcaml:{c}" + (" with storage mcaml:tmp args" if c == "m" else "")

    def body(self, n, macro, calls):
        out = []
        for _ in range(n):
            c = self.cmd(macro, calls)
            out.append("$" + c if "$(" in c else c)
        return out

    def program(self, size=8):
        fs = {}
        r = self.r
        fs["h"] = self.body(r.randint(1, 4), False, [])
        fs["m"] = self.body(r.randint(1, 3), True, []) + \
            [f"$execute store result score $r1 vars run data get storage mcaml:heap a[$(i)] 1"]
        # structural recursion on param_1 (only it may change param_1)
        safe = [c for c in self.body(r.randint(1, 4), False, ["h"]) if "param_1" not in c]
        fs["h"] = [c for c in fs["h"] if "param_1" not in c]
        go = "execute if score param_1 vars matches 1.. "
        rec = "run return run function mcaml:rec" if r.random() < .4 else "run function mcaml:rec"
        fs["rec"] = safe + [go + "run " + S + "remove param_1 vars 1", go + rec] + \
            [c for c in self.body(r.randint(0, 2), False, []) if "param_1" not in c]
        fs["f"] = self.body(r.randint(2, size), False, ["h", "m", "rec"])
        return fs


def write(d, fs):
    shutil.rmtree(d, ignore_errors=True)
    os.makedirs(d)
    for f, ls in fs.items():
        with open(os.path.join(d, f + ".mcfunction"), "w") as fh:
            fh.write("\n".join(ls) + "\n")


def trial(rng, names, roots, fields, small=False):
    t = {}
    for n in names:
        if n == "$c256" or n in diff_sim.RESULT:
            continue
        k = rng.random()
        t[n] = (rng.randint(-3, 5) if k < .5 or small else rng.choice(diff_sim.EDGE) if k < .8
                else rng.randint(-2**31, 2**31 - 1))
    if "param_1" in t:
        t["param_1"] = rng.randint(-1, 4)
    for r in roots:
        fs = fields.get(r)
        t[r] = [({f: rng.randint(-2, 6) for f in fs if rng.random() < .8} if fs and rng.random() < .85
                 else rng.randint(-5, 9)) for _ in range(rng.randint(0, 5))]
        # an NBT list literal in vanilla may mix kinds; so does the model
    return t


def model(a):
    bad = 0
    stats = collections.Counter()
    for i in range(a.seed, a.seed + a.count):
        rng = random.Random(i)
        d = os.path.join(OUT, f"model{i}")
        write(d, Gen(rng).program())
        tab, why = diff_sim.table(d, "f")
        if tab is None:
            stats["unsupported"] += 1
            print(f"seed {i}: unsupported: {why}")
            bad += 1
            continue
        names, roots = tab
        fields = {"@mcaml:objpool/cells": ["h", "t"]}
        ts = [trial(rng, names, roots, fields) for _ in range(12)]
        sims = [diff_sim.sim_eval(d, "f", names, roots, t, 20000) for t in ts]
        live = [(t, s) for t, s in zip(ts, sims) if s is not None and s[0] != "sim-error"]
        stats["cut"] += len(ts) - len(live)
        lean = diff_sim._lean_run(d, "f", [t for t, _ in live], 60, 2000) if live else []
        ok = lean is not None
        if not ok:
            print(f"seed {i}: Lean timed out")
        for (t, s), l in zip(live, lean or []):
            if l is None:
                stats["cut"] += 1
                continue
            stats["trials"] += 1
            diff = {k: (l[0][k], s[0].get(k)) for k in names
                    if not k.startswith("$macro:") and l[0][k] != s[0].get(k)}
            diff.update({k: (l[1][k], s[1].get(k)) for k in roots if l[1][k] != s[1].get(k)})
            if l[2] != s[2]:
                diff["say"] = (l[2], s[2])
            if diff:
                ok = False
                print(f"seed {i}: MISMATCH (lean, sim) {diff}\n  inputs {t}\n  {d}")
                break
        if ok:
            shutil.rmtree(d)
        else:
            bad += 1
    print(f"model: {a.count} programs, {dict(stats)}, {bad} bad")
    return bad


def mutate(rng, fs, pool, only=None):
    """One random edit; returns the changed files."""
    fs = {k: list(v) for k, v in fs.items()}
    f = only or rng.choice([k for k in fs if fs[k]])
    ls = fs[f]
    i = rng.randrange(len(ls))
    k = rng.randrange(9)
    l = ls[i]
    if k == 0:
        del ls[i]
    elif k == 1 and len(ls) > 1:
        j = rng.randrange(len(ls))
        ls[i], ls[j] = ls[j], ls[i]
    elif k == 2:
        nums = list(re.finditer(r"(?<![\w$.\[])-?\d+(?![\w\].])", l))
        if nums:
            m = rng.choice(nums)
            v = max(0, int(m[0]) + rng.choice([1, -1])) if re.search(r"add |remove |int 1", l) \
                else max(-2**31, min(2**31 - 1, int(m[0]) + rng.choice([1, -1])))
            if not l[:m.start()].rstrip().endswith(("int", "]")):
                ls[i] = l[:m.start()] + str(v) + l[m.end():]
    elif k == 3:
        ls[i] = l.replace(" if ", "\0").replace(" unless ", " if ").replace("\0", " unless ") \
            if rng.random() < .5 else re.sub(r" (if|unless) score \S+ vars (matches \S+|[<>=]+ \S+ vars)",
                                             "", l, count=1).replace("execute run ", "")
    elif k == 4:
        vs = re.findall(r"(\S+) vars", l)
        if vs:
            v = rng.choice(vs)
            ls[i] = l.replace(f"{v} vars", f"{rng.choice(pool)} vars", 1)
    elif k == 5:
        ls[i] = re.sub(r"vars (=|\+=|-=|<|>|<=|>=) ",
                       lambda m: f"vars {rng.choice(['=', '<', '>'])} ", l, count=1)
    elif k == 6:
        ls.insert(i, rng.choice([S + f"set {rng.choice(pool)} vars {rng.randint(0, 2)}",
                                 S + f"operation {rng.choice(pool)} vars = {rng.choice(pool)} vars",
                                 "return 0", "return 1"]))
    elif k == 7:
        ls.insert(rng.randrange(len(ls) + 1), l)
    else:
        n = rng.randint(1, 2)
        for _ in range(n):
            if ls:
                del ls[rng.randrange(len(ls))]
    if not ls:
        ls.append("# empty")
    return fs


def attack(ref, cand, fn, seed, trials=150):
    """Search for an observable difference between two builds in sim.py."""
    rng = random.Random(seed)
    tabs = [diff_sim.table(d, fn)[0] for d in (ref, cand)]
    names = sorted(set(tabs[0][0]) | set(tabs[1][0]))
    roots = sorted(set(tabs[0][1]) | set(tabs[1][1]))
    fields = mcequiv.list_fields([ref, cand])
    text = "".join((b or b"").decode() for b in mcequiv.reachable([ref], fn).values())
    own = (mcequiv._read(ref, fn) or b"").decode()
    may = set(re.findall(r"players (?:set|add|remove|operation) (\S+) vars", text)) \
        | set(re.findall(r"store (?:result|success) score (\S+) vars", text)) \
        | set(re.findall(r"vars >< (\S+) vars", text))
    scratch = lambda n: (re.fullmatch(r"\$r\d+|\$arr_result|\$arr_set_val|\$fmul_t|\$code|"  # noqa: E731
                                      r"\$apply_arg_\d+", n) or n.startswith(("$macro:", "@mcaml:tmp/")))
    done = 0
    for i in range(trials):
        t = trial(rng, names, roots, fields, small=i % 2 == 0)
        gone = set()
        if i % 3 == 0:  # unset scores
            gone = {n for n in names if n[0] != "@" and not n.startswith("$macro:")
                    and n != "$c256" and rng.random() < .4}

        def run(d, tr, keep):
            w = Run(d, fn, names, roots, tr, keep)
            return w.world
        rw = run(ref, t, gone)
        if rw is None:
            continue

        def obs(w):
            sc = {n: w.scores.get(n, 0) for n in names if n[0] not in "@" and
                  (not scratch(n) or (n not in may and not n.startswith("$macro:"))
                   or (n == "$arr_result" and re.search(r"(score|set|operation|add) \$arr_result", own)))}
            ls = {r: diff_sim.sim_list(w, r) for r in roots}
            # (`execute if function` treats nothing, 0 and a failure alike.)
            ret = w.fn_result[1] if w.fn_result and w.fn_result[0] else 0
            return sc, ls, list(w.say), ret
        ro = obs(rw)
        if gone:
            # Only states the reference handles without noticing the unset
            # scores: filling them in must not change what it does.
            fine = True
            for z in range(3):
                t2 = dict(t)
                for n in gone:
                    t2[n] = 0 if z == 0 else rng.choice([1, -1, 5, 2**31 - 1])
                w2 = run(ref, t2, set())
                if w2 is None:
                    fine = False
                    break
                o2 = obs(w2)
                same = {k for k in o2[0] if k not in gone or k in may}
                if o2[1:] != ro[1:] or any(o2[0][k] != ro[0][k] for k in same):
                    fine = False
                    break
            if not fine:
                continue
        cw = run(cand, t, gone)
        if cw is None:
            return {"inputs": t, "unset": sorted(gone), "why": "candidate does not finish"}
        co = obs(cw)
        done += 1
        if co != ro:
            d = {k: (ro[0][k], co[0][k]) for k in ro[0] if ro[0][k] != co[0][k]}
            return {"inputs": t, "unset": sorted(gone), "scores": d, "lists": (ro[1], co[1]),
                    "say": (ro[2], co[2]), "ret": (ro[3], co[3])}
    return None


class Run:
    """diff_sim.sim_run with some scores left unset."""

    def __init__(self, d, fn, names, roots, t, unset):
        w = diff_sim.sim_run(d, fn, [n for n in names if n not in unset], roots, t, 20000)
        self.world = None if w is None or isinstance(w, tuple) else w


def one_mutant(seed, builds):
    rng = random.Random(seed)
    d = os.path.join(OUT, f"mut{seed}")
    ref, cand = os.path.join(d, "ref"), os.path.join(d, "cand")
    if builds:
        b, fn = builds[seed % len(builds)]
        files = mcequiv.reachable([b], fn)
        fs = {k: v.decode().split("\n")[:-1] for k, v in files.items() if v is not None}
        pool = sorted(set(re.findall(r"(\S+) vars", "\n".join(fs[fn])))) or ["$ret"]
        mut = fs
        for _ in range(rng.choice([1, 1, 2])):
            mut = mutate(rng, mut, pool, only=fn if rng.random() < .7 else None)
    else:
        fs, fn, pool = Gen(rng).program(5), "f", SLOTS
        mut = fs
        for _ in range(rng.choice([1, 1, 2])):
            mut = mutate(rng, mut, pool)
    if mut == fs:
        return seed, "same", None
    write(ref, fs)
    write(cand, mut)
    if diff_sim.table(ref, fn)[0] is None:
        shutil.rmtree(d)
        return seed, "unsupported", None
    r = mcequiv.check_lean(ref, cand, fn, 10, wall=120)
    v = r["verdict"]
    info = None
    if v == "proved":
        info = attack(ref, cand, fn, seed)
        if info:
            v = "UNSOUND"
    elif v in ("error", "unconfirmed"):
        info = {k: r.get(k) for k in ("reason", "inputs", "diffs", "file")}
        w = attack(ref, cand, fn, seed)
        if w:
            info["sim_witness"] = w
            v += "-but-different"
        else:
            v += "-maybe-equal"
    if info is None:
        shutil.rmtree(d)
    else:
        with open(os.path.join(d, "info.json"), "w") as f:
            json.dump({"fn": fn, "verdict": v, "info": info}, f, indent=1, default=str)
    if r.get("file") and v in ("refuted", "timeout") and os.path.exists(r["file"]):
        os.unlink(r["file"])
    return seed, v, info


def mutants(a):
    builds = None
    if a.builds:
        builds = []
        for b in sorted(os.listdir(a.builds)):
            p = os.path.join(a.builds, b)
            for f in sorted(os.listdir(p)):
                fn = f[:-len(".mcfunction")]
                if f.endswith(".mcfunction"):
                    n = sum((x or b"").count(b"\n") for x in mcequiv.reachable([p], fn).values())
                    if n <= a.max_lines:
                        builds.append((p, fn))
        random.Random(1).shuffle(builds)
    stats = collections.Counter()
    with cf.ProcessPoolExecutor(a.jobs) as ex:
        futs = [ex.submit(one_mutant, s, builds) for s in range(a.seed, a.seed + a.count)]
        for fu in cf.as_completed(futs):
            seed, v, info = fu.result()
            stats[v] += 1
            if info is not None:
                print(f"seed {seed}: {v} {json.dumps(info, default=str)[:700]}", flush=True)
    print(f"mutants: {dict(stats)}")
    return stats["UNSOUND"] + sum(n for k, n in stats.items() if k.startswith(("error", "unconfirmed")))


def main():
    ap = argparse.ArgumentParser(description=__doc__,
                                 formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("mode", choices=["model", "mutants"])
    ap.add_argument("--seed", type=int, default=1)
    ap.add_argument("--count", type=int, default=100)
    ap.add_argument("--jobs", type=int, default=2)
    ap.add_argument("--builds")
    ap.add_argument("--max-lines", type=int, default=60)
    a = ap.parse_args()
    os.makedirs(OUT, exist_ok=True)
    return 1 if {"model": model, "mutants": mutants}[a.mode](a) else 0


if __name__ == "__main__":
    sys.exit(main())
