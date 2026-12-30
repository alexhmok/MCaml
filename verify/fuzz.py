#!/usr/bin/env python3
"""Fuzzers for the checker itself.

  fuzz.py model [--seed S] [--count N]
      Random programs over every supported command form: the Lean model
      (`mcverify eval`) must agree with sim/sim.py on every slot, list,
      `say` line and return value.

  fuzz.py server [--seed S] [--count N]
      The same programs on a real vanilla server (diff_server.py), against
      both the Lean model and sim.py: scores, lists, `say`, return value.

  fuzz.py scan [--seed S] [--count N] [--builds ROOT]
      The static scan (Mcf/Scan.lean) against sim.py with scores really
      unset: every score a run changes must be in its `writes`, and every
      condition, `get` or display that meets an unset score must be in its
      `tests`.

  fuzz.py mutants [--seed S] [--count N] [--jobs J] [--builds ROOT]
      Random small programs (or, with --builds, functions of real compiler
      output) against random mutations of themselves, through the whole
      checker. A `proved` mutant is then attacked in sim.py: many states,
      including ones with scores unset, must give the same observable result,
      and it may only change registers the reference may change. Any
      difference is a SOUNDNESS bug. That and `error` verdicts fail the
      run. `unconfirmed` ones are only reported: `-maybe-equal` (often a true
      equivalence the oracle rule cannot prove), `-but-different` (rightly
      refused, but the witness search missed the state sim.py found) and
      `-nonterminating` (the mutant never finishes).

      With --hints: mutants of the candidates in cases/ that carry hints
      (`#!` lines, `.sum` files): their commands, closed forms and claims.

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
trial = diff_sim.random_state

OUT = os.path.join(HERE, "work", "fuzz")
S = "scoreboard players "
SLOTS = ["$r0", "$r1", "$r2", "$ret", "param_0", "param_1", "$ref_a", "$g", "$n"]
# Slots compiled code never tests unset (Scan.compilerSet); others, named in a
# `cmd!`, may be tested unset on purpose.
COMPILER_SET = re.compile(r"\$r\d+$|\$(ret|arr_\w+|fmul_t|code|objpool_next)$|"
                          r"\$apply_arg_|param_|\$ref_|\$region_save_")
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
        if self.r.random() < .12:
            return "mcaml:tmp args.i"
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
        if self.r.random() < .15:
            return f"data modify storage mcaml:tmp args.i set value {self.r.choice(CONST)}"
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


def snbt_list(text):
    """`[1, {h: 2}, …]` as `data get storage` prints it."""
    text = text[text.index("["):text.rindex("]") + 1]
    return json.loads(re.sub(r"(\w+): ", r'"\1": ', text))


def server(a):
    import diff_server
    g = diff_server.Ground()
    d = os.path.join(OUT, "server")
    shutil.rmtree(d, ignore_errors=True)
    os.makedirs(d)
    plan = []
    for i in range(a.seed, a.seed + a.count):
        rng = random.Random(i)
        fs = {f"p{i}{k}": [re.sub(r"function mcaml:(\w+)", rf"function mcaml:p{i}\1", l) for l in v]
              for k, v in Gen(rng).program().items()}
        for f, ls in fs.items():
            with open(os.path.join(d, f + ".mcfunction"), "w") as fh:
                fh.write("\n".join(ls) + "\n")
        tab = diff_sim.table(d, f"p{i}f")[0]
        names, roots = tab
        for j in range(4):
            t = trial(rng, names, roots, {"@mcaml:objpool/cells": ["h", "t"]})
            up = []
            for n, v in t.items():
                if n.startswith("$macro:"):
                    continue
                if n in roots or n[0] == "@":
                    sid, path = n[1:].split("/", 1)
                    up.append(f"data modify storage {sid} {path} set value "
                              + (diff_sim.snbt(v) if n in roots else str(v)))
                else:
                    up.append(S + f"set {n} vars {v}")
            up += [S + "set $out vars 0", f"execute store result score $out vars run function mcaml:p{i}f"]
            w = f"w{i}_{j}"
            with open(os.path.join(d, w + ".mcfunction"), "w") as fh:
                fh.write("\n".join(up) + "\n")
            plan.append((i, w, names, roots, t))
    files = g.install(d)
    bad = n = cut = 0
    g.set_chain_limit(200000)
    for i, w, names, roots, t in plan:
        s = diff_sim.sim_eval(d, f"p{i}f", names, roots, t, 20000)
        if s is None or s[0] == "sim-error":
            cut += 1
            continue
        lean = diff_sim._lean_run(d, f"p{i}f", [t], 60, 2000)[0]
        g.reset({w: files[w], "x": "".join(files[k] for k in files if k.startswith(f"p{i}")
                                           and not k[len(f"p{i}"):][0].isdigit())})
        says = g.run(w)
        got = {k: g.get(k) for k in names if k[0] != "@" and not k.startswith("$macro:")}
        got["@return/frame.val"] = g.get("$out")
        for r in roots:
            sid, path = r[1:].split("/", 1)
            got[r] = snbt_list(g.s.cmd(f"data get storage {sid} {path}"))
        got["say"] = says
        n += 1
        for who, (v, ls, sy) in (("lean", lean), ("sim", s)):
            exp = dict(v, **ls, say=sy)
            diff = {k: (got[k], exp[k]) for k in got if got[k] != exp[k]}
            if diff:
                bad += 1
                print(f"seed {i} {w}: MISMATCH (server, {who}) {diff}\n  inputs {t}")
    print(f"server: {n} runs, {cut} cut, {bad} mismatches")
    return bad


class Watch(dict):
    """Scores that record tests of an unset holder and every write. sim.py
    tests with `.get` / `in` / `[]`; `operation` creates its operands with
    `setdefault` first."""

    def __init__(self, init):
        super().__init__(init)
        self.missed, self.wrote = set(), set()

    def get(self, k, d=None):
        if k not in self and d is None:  # (`add` reads with a default of 0)
            self.missed.add(k)
        return super().get(k, d)

    def __missing__(self, k):
        self.missed.add(k)
        raise KeyError(k)

    def __setitem__(self, k, v):
        self.wrote.add(k)
        super().__setitem__(k, v)


def scan_one(d, fn, rng, trials):
    r = diff_sim.subprocess.run([diff_sim.MCVERIFY, "scan", d, fn], capture_output=True, text=True)
    if r.returncode:
        return None
    out = {k: set(v.split()) for k, _, v in (l.partition(":") for l in r.stdout.splitlines())}
    w, t = out["writes"], out["tests"]
    names, roots = diff_sim.table(d, fn)[0]
    fields = mcequiv.list_fields([d])
    sim = diff_sim.sim
    macro = "$(" in (mcequiv._read(d, fn) or b"").decode()
    for _ in range(trials):
        tr = trial(rng, names, roots, fields)
        sim.DIR = d
        world = sim.World()
        world.chain_limit = 20000
        p = rng.choice([0, .3, .7, 1])
        world.scores = Watch({n: v for n, v in tr.items() if n[0] not in "@" and
                              not n.startswith("$macro:") and rng.random() >= p})
        for n, v in tr.items():
            if n[0] == "@":
                sid, path = n[1:].split("/", 1)
                if n in roots:
                    world.storage.setdefault(sid, {})[path] = copy.deepcopy(v)
                else:
                    rec, f = path.split(".", 1)
                    world.storage.setdefault(sid, {}).setdefault(rec, {})[f] = v
        world.scores.wrote.clear()
        args = {k: str(v) for k, v in world.storage.get("mcaml:tmp", {}).get("args", {}).items()}
        with diff_sim.contextlib.redirect_stderr(diff_sim.io.StringIO()):
            try:
                sim.run_function(world, fn, macros=args if macro else None)
            except RecursionError:
                continue
        # The first test of a slot is what counts: once one was met unset,
        # the run is outside what the scan describes.
        bad = {}
        if not world.scores.missed & t and world.scores.missed - {"$c256"}:
            bad["untold tests of unset scores"] = sorted(world.scores.missed)
        if world.scores.wrote - w:
            bad["untold writes"] = sorted(world.scores.wrote - w)
        if bad:
            return bad, tr
    return {}, None


def scan(a):
    bad = n = 0
    if a.builds:
        jobs = [(os.path.join(a.builds, b), f[:-11]) for b in sorted(os.listdir(a.builds))
                for f in sorted(os.listdir(os.path.join(a.builds, b))) if f.endswith(".mcfunction")]
    else:
        jobs = range(a.seed, a.seed + a.count)
    for j in jobs:
        if a.builds:
            d, fn = j
            rng = random.Random(fn)
        else:
            rng = random.Random(j)
            d, fn = os.path.join(OUT, f"scan{j}"), "f"
            write(d, Gen(rng).program())
        r = scan_one(d, fn, rng, 10 if a.builds else 25)
        n += r is not None
        if r and r[0]:
            bad += 1
            print(f"{d} {fn}: {r[0]}\n  inputs {r[1]}")
        elif not a.builds:
            shutil.rmtree(d)
    print(f"scan: {n} functions, {bad} bad")
    return bad


def on_cycle(files):
    """The functions among `files` that can call themselves."""
    calls = {f: {g for g in re.findall(r"function mcaml:([\w/]+)", (b or b"").decode()) if g in files}
             for f, b in files.items()}
    out = []
    for f in files:
        seen, todo = set(), list(calls[f])
        while todo:
            g = todo.pop()
            if g not in seen:
                seen.add(g)
                todo += calls[g]
        if f in seen:
            out.append(f)
    return sorted(out)


def rename_reg(rng, ls):
    """Use another register for one of them, everywhere in the file or from
    some line on: right if the old one is dead there, wrong if a caller or
    a helper still reads it."""
    regs = sorted(set(re.findall(r"\$r\d+(?= vars)", "\n".join(ls))))
    if not regs:
        return ls
    a, b = rng.choice(regs), f"$r{rng.randrange(len(regs) + 3)}"
    i = 0 if rng.random() < .6 else rng.randrange(len(ls))
    swap = rng.random() < .5
    return ls[:i] + [re.sub(r"\$r\d+(?= vars)", lambda m: b if m[0] == a else
                            a if swap and m[0] == b else m[0], l) for l in ls[i:]]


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
    shares = re.search(r"(_call|__arm)\d+$", fn)  # its registers are its caller's
    scratch = lambda n: not (shares and re.fullmatch(r"\$r\d+", n)) and (re.fullmatch(r"\$r\d+|\$arr_result|\$arr_set_val|\$fmul_t|\$code|"  # noqa: E731
                                      r"\$apply_arg_\d+", n) or n.startswith(("$macro:", "@mcaml:tmp/")))
    done = 0
    # A compiler slot the reference tests is one its callers set.
    r = diff_sim.subprocess.run([diff_sim.MCVERIFY, "scan", ref, fn], capture_output=True, text=True)
    is_set = {n for l in r.stdout.splitlines() if l.startswith("tests: ")
              for n in l.split()[1:] if COMPILER_SET.match(n)}
    for i in range(trials):
        t = trial(rng, names, roots, fields, small=i % 2 == 0)
        gone = set()
        if i % 3 == 0:  # unset scores
            gone = {n for n in names if n[0] != "@" and not n.startswith("$macro:")
                    and n != "$c256" and n not in is_set and rng.random() < .5}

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
            # Whether a score exists shows in later conditions on it.
            have = {n for n in names if n in w.scores and not scratch(n) and not COMPILER_SET.match(n)}
            return sc, ls, list(w.say), ret, have
        ro = obs(rw)
        if any(COMPILER_SET.match(n) for n in gone):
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
                if o2[1:4] != ro[1:4] or any(o2[0][k] != ro[0][k] for k in same):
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
                    "say": (ro[2], co[2]), "ret": (ro[3], co[3]), "set": sorted(ro[4] ^ co[4])}
    return None


class Run:
    """diff_sim.sim_run with some scores left unset."""

    def __init__(self, d, fn, names, roots, t, unset):
        w = diff_sim.sim_run(d, fn, [n for n in names if n not in unset], roots, t, 20000)
        self.world = None if w is None or isinstance(w, tuple) else w


def hinted_cases():
    """The provable cases whose candidate has hints."""
    root = os.path.join(HERE, "cases")
    out = []
    for c in sorted(os.listdir(root)):
        d = os.path.join(root, c)
        with open(os.path.join(d, "case.json")) as f:
            spec = json.load(f)
        if spec["expect"] == "proved" and mcequiv.has_hints(os.path.join(d, "cand")):
            out.append((d, spec["fn"]))
    return out


def mutate_hinted(rng, fs):
    """`mutate` for {file name: lines} with hints. Commands and claims change
    apart; a formula may change the same way in the code and in the `.sum`
    that vouches for it."""
    head = {f: [l for l in ls if l.startswith("#")] for f, ls in fs.items()}
    body = {f: [l for l in ls if not l.startswith("#")] for f, ls in fs.items()}
    pool = sorted(set(re.findall(r"(\S+) vars", "\n".join(sum(body.values(), [])))))
    claims = [f for f in head if any("matches" in l or "unroll" in l for l in head[f])]
    if claims and rng.random() < .3:
        f = rng.choice(claims)
        i = rng.choice([i for i, l in enumerate(head[f]) if "matches" in l or "unroll" in l])
        m = rng.choice(list(re.finditer(r"(?<![\w$.])-?\d+|(?<=\.\.)\d+", head[f][i])))
        head[f][i] = head[f][i][:m.start()] + str(int(m[0]) + rng.choice([1, -1])) + head[f][i][m.end():]
    else:
        f = rng.choice([f for f in body if body[f]])
        twins = [g for g in body if body[g] == body[f]]
        new = mutate(rng, body, pool, only=f)[f]
        for g in twins if rng.random() < .8 else [f]:
            body[g] = list(new)
    return {f: head[f] + body[f] for f in fs}


def try_hinted(seed, cases):
    rng = random.Random(seed)
    src, fn = cases[seed % len(cases)]
    d = os.path.join(OUT, f"hint{seed}")
    ref, cand = os.path.join(d, "ref"), os.path.join(d, "cand")
    shutil.rmtree(d, ignore_errors=True)
    shutil.copytree(src, d)
    fs = {}
    for f in sorted(os.listdir(cand)):
        with open(os.path.join(cand, f)) as h:
            fs[f] = h.read().splitlines()
    mut = fs
    for _ in range(rng.choice([1, 1, 2])):
        mut = mutate_hinted(rng, mut)
    if mut == fs:
        shutil.rmtree(d)
        return seed, "same", None
    for f, ls in mut.items():
        with open(os.path.join(cand, f), "w") as h:
            h.write("\n".join(ls) + "\n")
    r = mcequiv.check_lean(ref, cand, fn, 10, wall=200)
    v = r["verdict"]
    info = None
    if v == "proved":
        full = mcequiv.overlay_dir(ref, cand)
        try:
            info = attack(ref, full, fn, seed, trials=400)
        finally:
            shutil.rmtree(full, ignore_errors=True)
        if info:
            v = "UNSOUND"
    elif v == "error":
        info = {k: r.get(k) for k in ("reason", "file")}
    if info is None:
        shutil.rmtree(d)
    if r.get("file") and v != "UNSOUND" and v != "error" and os.path.exists(r["file"]):
        os.unlink(r["file"])
    return seed, v, info


def one_mutant(seed, builds, recursive=False, hints=False):
    try:
        return try_hinted(seed, builds) if hints else try_mutant(seed, builds, recursive)
    except Exception as e:  # noqa: BLE001 (a crash of the checker is a finding)
        return seed, "error-crash", {"exception": repr(e)[:500]}


def try_mutant(seed, builds, recursive=False):
    rng = random.Random(seed)
    d = os.path.join(OUT, f"mut{seed}")
    ref, cand = os.path.join(d, "ref"), os.path.join(d, "cand")
    if builds:
        b, fn = builds[seed % len(builds)]
        files = mcequiv.reachable([b], fn)
        fs = {k: v.decode().split("\n")[:-1] for k, v in files.items() if v is not None}
        pool = sorted(set(re.findall(r"(\S+) vars", "\n".join(fs[fn])))) or ["$ret"]
        mut = fs
        cyc = on_cycle(files) if recursive else []
        for _ in range(rng.choice([1, 1, 2])):
            f = rng.choice(cyc) if cyc and rng.random() < .85 else fn if rng.random() < .7 else None
            if cyc and f and rng.random() < .5:
                mut = dict(mut, **{f: rename_reg(rng, mut[f])})
            else:
                mut = mutate(rng, mut, pool, only=f)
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
        elif recursive:
            v = f"proved ({r.get('mode')})"
    elif v in ("error", "unconfirmed"):
        info = {k: r.get(k) for k in ("reason", "inputs", "diffs", "file")}
        w = attack(ref, cand, fn, seed)
        if w:
            info["sim_witness"] = w
            # Refusing a candidate that never finishes is right.
            v += "-nonterminating" if w.get("why") else "-but-different"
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
    builds = hinted_cases() if a.hints else None
    if a.builds:
        builds = []
        for b in sorted(os.listdir(a.builds)):
            p = os.path.join(a.builds, b)
            for f in sorted(os.listdir(p)):
                fn = f[:-len(".mcfunction")]
                if f.endswith(".mcfunction"):
                    n = sum((x or b"").count(b"\n") for x in mcequiv.reachable([p], fn).values())
                    if n <= a.max_lines and (not a.recursive or on_cycle(mcequiv.reachable([p], fn))):
                        builds.append((p, fn))
        random.Random(1).shuffle(builds)
    stats = collections.Counter()
    with cf.ProcessPoolExecutor(a.jobs) as ex:
        futs = [ex.submit(one_mutant, s, builds, a.recursive, a.hints) for s in range(a.seed, a.seed + a.count)]
        for fu in cf.as_completed(futs):
            seed, v, info = fu.result()
            stats[v] += 1
            if info is not None:
                print(f"seed {seed}: {v} {json.dumps(info, default=str)[:700]}", flush=True)
    print(f"mutants: {dict(stats)}")
    return stats["UNSOUND"] + sum(n for k, n in stats.items() if k.startswith("error"))


def main():
    ap = argparse.ArgumentParser(description=__doc__,
                                 formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("mode", choices=["model", "server", "scan", "mutants"])
    ap.add_argument("--seed", type=int, default=1)
    ap.add_argument("--count", type=int, default=100)
    ap.add_argument("--jobs", type=int, default=2)
    ap.add_argument("--builds")
    ap.add_argument("--max-lines", type=int, default=60)
    ap.add_argument("--recursive", action="store_true",
                    help="mutants of --builds: only functions that reach recursion, changing mostly "
                         "the recursive ones and their registers")
    ap.add_argument("--hints", action="store_true",
                    help="mutants of the candidates in cases/ that carry hints")
    a = ap.parse_args()
    os.makedirs(OUT, exist_ok=True)
    return 1 if {"model": model, "server": server, "scan": scan, "mutants": mutants}[a.mode](a) else 0


if __name__ == "__main__":
    sys.exit(main())
