#!/usr/bin/env python3
"""Run proto.py's string operations on hostile pairs of strings, in
sim/sim.py and (--server) on a vanilla server.

Every result is compared with Python's; with --server also the sim's whole
state after each operation (the scores, `mcaml:objpool`, `mcaml:tmp j` and
the text a component shows) with the server's.

    python3 verify/strings/fuzz.py [--server] [--mc-version 26.3]
                                   [--server-root DIR] [--seed 5]

--server starts verify/server's headless server for that version unless one
already runs in its folder, and stops only one it started.
"""
import argparse
import os
import random
import re
import shutil
import sys
import tempfile

HERE = os.path.dirname(os.path.abspath(__file__))
REPO = os.path.dirname(os.path.dirname(HERE))
for d in (HERE, os.path.join(REPO, "sim"), os.path.join(REPO, "verify", "server")):
    sys.path.insert(0, d)
import sim  # noqa: E402
from proto import FILES, H, lit  # noqa: E402

ALPHA = 'abcAB 01"\\\'{}$()n.,;é§x]['+'日'
SCORES = ("$d", "$ok", "$arr_result", "$objpool_next")
SHOW = '{"storage":"mcaml:objpool","nbt":"cells[-1].s","interpret":1}'


def make_pairs(seed):
    r = random.Random(seed)

    def rs(n):
        return "".join(r.choice(ALPHA) for _ in range(n))
    out = []
    for t in range(60):
        a = rs(r.choice([0, 1, 2, 3, 5, 9, 17, 40]))
        b = rs(r.choice([0, 1, 2, 3, 5, 9, 17]))
        if t % 4 == 1:
            b = a[:r.randint(0, len(a))] + rs(1)
        if t % 4 == 2:
            b = a
        out.append((a, b))
    out += [("\\", "n"), ("\\u004", "1"), ('"', ""), ('","', ""),
            ("a\\", '"b'), ("$(a)", "$(b)"), ("x😀", "é"),
            ("q" * 300 + '"', "\\" * 40), ("plain", "text")]
    # contents int_of_str is about
    out += [("-5", "007"), ("+5", "5 "), ("2147483648", "-2147483648"),
            ("", "0x10")]
    return out


def units(s):
    b = s.encode("utf-16-le")
    return [b[i] | b[i + 1] << 8 for i in range(0, len(b), 2)]


def plan(pairs, seed):
    """[(function to run, {score: value} set before, expected or None)];
    expected is ("cell", string) for a new string or ("d"|"ok", int)."""
    r = random.Random(seed + 1)
    out = []
    for k, (a, b) in enumerate(pairs):
        n = len(units(a))
        out.append((f"p{k}", {}, None))
        out.append(("w_eq", {}, ("$d", int(a == b))))
        # codes above 255 are numbered as they are met, not by value
        known = all(u < 256 for u in units(a + b))
        out.append(("w_cmp", {}, ("$d", (a > b) - (a < b)) if known else None))
        out.append(("w_len", {}, ("$d", n)))
        out.append(("w_eqlit", {}, ("$d", int(a == "abc"))))
        out.append(("w_print", {}, None))
        if n:
            i = r.randrange(n)
            u = units(a)[i]
            out.append(("w_nth", {"$i": i}, ("$d", u) if u < 256 else None))
        i = r.randint(0, n)
        j = r.randint(0, n - i)
        cut = b"".join(u.to_bytes(2, "little") for u in units(a)[i:i + j])
        try:
            want = ("cell", cut.decode("utf-16-le"))
        except UnicodeDecodeError:      # half of a surrogate pair
            want = None
        out.append(("w_sub", {"$i": i, "$j": j}, want))
        m = re.fullmatch("-?[0-9]+", a)
        ok = bool(m) and -2**31 <= int(a) < 2**31
        out.append(("w_toint", {}, ("$ok", int(ok))))
        if ok:
            out.append(("w_toint", {}, ("$d", int(a))))
        i = r.choice([0, -1, 2**31 - 1, -2**31, r.randint(-999, 999)])
        out.append(("w_ofint", {"$i": i}, ("cell", str(i))))
        i = r.choice([34, 39, 92, 233, r.randint(32, 255)])
        out.append(("w_chr", {"$i": i}, ("cell", chr(i))))
        out.append(("w_cat", {}, ("cell", a + b)))
    return out


def setup_files(pairs):
    return {f"p{k}": f"data modify storage {H} cells set value "
                     f"[{{s:{lit(a)}}},{{s:{lit(b)}}}]\n"
                     "scoreboard players set $objpool_next vars 2\n"
                     "scoreboard players set $a vars 0\n"
                     "scoreboard players set $b vars 1\n"
            for k, (a, b) in enumerate(pairs)}


class Sim:
    def __init__(self, files):
        self.dir = tempfile.mkdtemp(prefix="mcv_str_")
        for name, text in files.items():
            with open(os.path.join(self.dir, name + ".mcfunction"), "w",
                      encoding="utf-8") as f:
                f.write(text.replace("bossbar set mcaml:b name", "tellraw @a"))
        sim.DIR = self.dir
        self.w = sim.World()

    def close(self):
        shutil.rmtree(self.dir, ignore_errors=True)

    def run(self, fn, scores):
        self.w.scores.update(scores)
        sim.run_function(self.w, fn)

    def score(self, name):
        return self.w.scores.get(name)

    def last(self):
        return sim.text(self.w.storage[H]["cells"][-1]["s"])

    def state(self):
        w = self.w
        show = sim._component(sim._parse_nbt_value(SHOW))
        return ([w.scores.get(n) for n in SCORES],
                sim.text(sim._snbt_text(w.storage[H], " ")),
                sim.text(sim._snbt_text(w.storage["mcaml:tmp"]["j"], " ")),
                sim.text(show(w)))


class Server:
    def __init__(self, files, version, root):
        import mcserver
        if root:
            mcserver.ROOT = os.path.abspath(root)
        why = mcserver.unavailable(version)
        if why:
            sys.exit(why)
        self.s = mcserver.Server(version)
        self.started = self.s._pid() is None
        self.s.start()
        self.s.install_functions(files)
        self.s.cmd('bossbar add mcaml:b ""')

    def close(self):
        self.s.cmd("bossbar remove mcaml:b")
        if self.started:
            self.s.stop()

    def run(self, fn, scores):
        for k, v in scores.items():
            self.s.cmd(f"scoreboard players set {k} vars {v}")
        self.s.cmd("function mcaml:" + fn)

    def score(self, name):
        m = re.search(r"has (-?\d+)",
                      self.s.cmd(f"scoreboard players get {name} vars"))
        return int(m.group(1)) if m else None

    def nbt(self, path):
        return self.s.cmd("data get storage " + path).split("contents: ", 1)[-1]

    def state(self):
        self.s.cmd("bossbar set mcaml:b name " + SHOW)
        shown = self.s.cmd("bossbar list")
        return ([self.score(n) for n in SCORES], self.nbt(H),
                self.nbt("mcaml:tmp j"),
                re.search(r"active: \[(.*)\]$", shown, re.S).group(1))


def main():
    ap = argparse.ArgumentParser(description=__doc__.split("\n")[0])
    ap.add_argument("--server", action="store_true")
    ap.add_argument("--mc-version", default="26.3")
    ap.add_argument("--server-root", help="folder of the server installs")
    ap.add_argument("--seed", type=int, default=5)
    a = ap.parse_args()
    pairs = make_pairs(a.seed)
    files = {**FILES, **setup_files(pairs)}
    s = Sim(files)
    v = Server(files, a.mc_version, a.server_root) if a.server else None
    runs = wrong = differ = 0
    try:
        for b in filter(None, (s, v)):
            b.run("rt_init", {"$ok": 0})
        pair = None
        for fn, scores, want in plan(pairs, a.seed):
            for b in filter(None, (s, v)):
                b.run(fn, scores)
            if fn[0] == "p":
                pair = pairs[int(fn[1:])]
                continue
            runs += 1
            if want:
                got = s.last() if want[0] == "cell" else s.score(want[0])
                if got != want[1]:
                    wrong += 1
                    print(f"WRONG {fn} {scores} on {pair!r}: "
                          f"{got!r}, expected {want[1]!r}")
            if v:
                # A lone half of a pair cannot be sent as UTF-8: `?`.
                mine, theirs = s.state(), v.state()
                mine = eval(re.sub(r"\\ud[89a-f]..", "?", repr(mine)))
                if mine != theirs:
                    differ += 1
                    print(f"DIFF {fn} {scores} on {pair!r}:\n"
                          f"  sim    {mine}\n  server {theirs}")
    finally:
        s.close()
        if v:
            v.close()
    print(f"strings: {len(pairs)} pairs, {runs} operations, {wrong} wrong"
          + (f", {differ} where the sim differs from {a.mc_version}" if v
             else " (sim only)"))
    return 1 if wrong or differ else 0


if __name__ == "__main__":
    sys.exit(main())
