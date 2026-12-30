#!/usr/bin/env python3
"""Run the string runtime (src/string_rt.ml) on hostile strings, in
sim/sim.py and (--server) on a vanilla server.

gen.exe writes each operation as a function `w_<op>`. Every result is
compared with Python's; with --server also the sim's whole state after each
operation (the scores, `mcaml:objpool`, `mcaml:tmp j`, `mcaml:out` and the
chat) with the server's.

    python3 verify/strings/fuzz.py [--server] [--mc-version 26.3]
                                   [--server-root DIR] [--seed 5] [--costs]

--server starts verify/server's headless server for that version unless one
already runs in its folder, and stops only one it started. --costs prints
what each operation cost in the sim when it did not stop, and the compiler's price.
"""
import argparse
import collections
import os
import random
import re
import shutil
import subprocess
import sys
import tempfile

HERE = os.path.dirname(os.path.abspath(__file__))
REPO = os.path.dirname(os.path.dirname(HERE))
for d in (os.path.join(REPO, "sim"), os.path.join(REPO, "verify", "server")):
    sys.path.insert(0, d)
import sim  # noqa: E402

GEN = os.path.join(REPO, "_build", "default", "verify", "strings", "gen.exe")
H = "mcaml:objpool"
ALPHA = 'abcAB 01"\\\'{}$()n.,;é§x]['+'日'
SCORES = ("$d", "$ok", "$arr_result", "$objpool_next", "$failed")
RCON_TEXT = 3500        # bytes; much longer answers break the connection
LITERALS = 2            # gen.ml's


def lit(s):
    return '"' + re.sub(r"[\0-\x1f]", lambda m: f"\\x{ord(m.group()):02x}",
                        s.replace("\\", "\\\\").replace('"', '\\"')) + '"'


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
    # attempts to satisfy a join's check with another structure
    out += [('x",h1:"y', 'z'), ('",h0:"",h1:"', ""), ('a",h1:b,h0:"a', "b"),
            ("a", 'b",h0:"a'), ('"}', '{"'), ("\\", "\\"), ('\\"', '"\\'),
            ('"' * 20, "\\" * 300), ("\n", "\0\r\x7f\t")]
    # contents int_of_str is about
    out += [("-5", "007"), ("+5", "5 "), ("2147483648", "-2147483648"),
            ("", "0x10")]
    return out


def units(s):
    b = s.encode("utf-16-le", "surrogatepass")
    return [b[i] | b[i + 1] << 8 for i in range(0, len(b), 2)]


def from_units(us):
    """None for half a surrogate pair: it cannot be shown or compared."""
    try:
        return b"".join(u.to_bytes(2, "little") for u in us).decode("utf-16-le")
    except UnicodeDecodeError:
        return None


def read_shapes(path):
    out = []
    for line in open(path, encoding="utf-8").read().splitlines():
        name, _, ps = line.partition("\t")
        out.append((name, [p for p in ps.split(" ") if p]))
    return out


FAILED = object()


def plan(pairs, shapes, literal0, seed):
    """[(function to run, {score: value} set before, checks)]: checks are
    ("cell", string), (score, int), ("chat", [message]), ("line", text) or
    FAILED; None where Python cannot say."""
    r = random.Random(seed + 1)
    out = []
    held = ""

    def position(n):
        return r.choice([-2**31, -2, -1, 0, n - 1, n, n + 1, 2**31 - 1,
                         r.randint(0, n), r.randint(0, n)])
    for k, (a, b) in enumerate(pairs):
        ua = units(a)
        n = len(ua)
        out.append((f"p{k}", {}, []))
        out.append(("w_eq", {}, [("$d", int(a == b))]))
        out.append(("w_neq", {}, [("$d", int(a != b))]))
        # codes above 255 are numbered as they are met, not by value
        known = all(u < 256 for u in units(a + b))
        out.append(("w_cmp", {}, [("$d", (a > b) - (a < b))] if known else []))
        out.append(("w_len", {}, [("$d", n)]))
        out.append(("w_eqlit", {}, [("$d", int(a == 'a"b\\ run $(b)'))]))
        for fn, i in [("w_nth", position(n)), ("w_nth", position(n)),
                      ("w_nth0", 0)]:
            if not 0 <= i < n:
                want = [FAILED]
            else:
                want = [("$d", ua[i])] if ua[i] < 256 else []
                want.append(("$failed", 0))
            out.append((fn, {"$i": i}, want))
        for fn in ("w_sub", "w_sub", "w_sub12"):
            i, j = (1, 2) if fn == "w_sub12" else (position(n), position(n))
            if fn == "w_sub" and r.random() < .5 and 0 <= i <= n:
                j = r.randint(0, n - i)
            if i < 0 or j < 0 or i + j > n:
                want = [FAILED]
            else:
                s = from_units(ua[i:i + j])
                want = [("$failed", 0)] + ([("cell", s)] if s is not None else [])
            out.append((fn, {"$i": i, "$j": j}, want))
        m = re.fullmatch("-?[0-9]+", a)
        ok = bool(m) and -2**31 <= int(a) < 2**31
        out.append(("w_toint", {}, [("$ok", int(ok))]
                    + ([("$d", int(a))] if ok else [])))
        i = r.choice([0, -1, 2**31 - 1, -2**31, r.randint(-999, 999)])
        out.append(("w_ofint", {"$i": i}, [("cell", str(i))]))
        c = r.choice([0, 10, 13, 34, 36, 39, 92, 127, 233, r.randint(0, 255)])
        out.append(("w_ofchar", {"$c": c}, [("cell", chr(c))]))
        c = r.choice([34, 92, 36, 39, r.randint(0, 255)])
        i = r.choice([-1, -2**31, 0, 1, 2, 3, r.randint(0, 40), 333, 1000001])
        out.append(("w_make", {"$i": i, "$c": c},
                    [("cell", chr(c) * i), ("$failed", 0)]
                    if 0 <= i <= 1000000 else [FAILED]))
        i = r.choice([-1, 256, 2**31 - 1, 0, 255, r.randint(0, 255)])
        out.append(("w_chr", {"$i": i},
                    [("$d", i), ("$failed", 0)] if 0 <= i < 256 else [FAILED]))
        for name, ps in shapes:
            if name.startswith("w_join") or name.startswith("w_print"):
                v = {"$i": r.choice([0, -7, 2**31 - 1, -2**31]),
                     "$j": r.randint(-99, 99), "$t": r.randint(0, 1),
                     "$c": r.choice([34, 92, 36, r.randint(32, 126)])}
                val = {"%a": a, "%b": b, "%i": str(v["$i"]), "%0": literal0,
                       "%j": str(v["$j"]), "%c": chr(v["$c"]),
                       "%t": "true" if v["$t"] else "false"}
                parts = [bytes.fromhex(p[1:]).decode() if p[0] == "="
                         else val[p] for p in ps]
                if name.startswith("w_join"):
                    out.append((name, v, [("cell", "".join(parts))]))
                    continue
                # the last newline of the CONSTANT text ends the message
                at = max((q for q, p in enumerate(ps)
                          if p[0] == "=" and "\n" in parts[q]), default=None)
                if at is None:
                    held += "".join(parts)
                    want = [("chat", [])]
                else:
                    head, tail = parts[at].rsplit("\n", 1)
                    want = [("chat", [held + "".join(parts[:at]) + head])]
                    held = tail + "".join(parts[at + 1:])
                out.append((name, v, want + [("line", held)]))
        if r.random() < .3:
            out.append(("w_flush", {}, [("chat", [held] if held else []),
                                        ("line", "")]))
            held = ""
        if r.random() < .3:
            out.append(("w_reset", {}, [("$objpool_next", LITERALS)]))
    return out


def setup_files(pairs):
    return {f"p{k}": "function mcaml:w_reset\n"
                     f"data modify storage {H} cells append value {{s:{lit(a)}}}\n"
                     f"data modify storage {H} cells append value {{s:{lit(b)}}}\n"
                     f"scoreboard players set $objpool_next vars {LITERALS + 2}\n"
                     f"scoreboard players set $a vars {LITERALS}\n"
                     f"scoreboard players set $b vars {LITERALS + 1}\n"
            for k, (a, b) in enumerate(pairs)}


# eqlit reads the shared copy of a cell
SETUP = {"obj_cell": "$data modify storage mcaml:tmp cell set from storage "
                     "mcaml:objpool cells[$(idx)]\n"}


class Sim:
    def __init__(self, files):
        self.dir = tempfile.mkdtemp(prefix="mcv_str_")
        for name, text in files.items():
            with open(os.path.join(self.dir, name + ".mcfunction"), "w",
                      encoding="utf-8", newline="\n") as f:
                f.write(text)
        sim.DIR = self.dir
        self.w = sim.World()

    def close(self):
        shutil.rmtree(self.dir, ignore_errors=True)

    def run(self, fn, scores):
        self.w.scores.update(scores)
        self.w.chat.clear()
        sim.run_function(self.w, fn)
        if self.w.chain_aborts:
            raise RuntimeError(self.w.chain_aborts)

    def score(self, name):
        return self.w.scores.get(name)

    def last(self):
        return sim.text(self.w.storage[H]["cells"][-1]["s"])

    def line(self):
        return sim.text("".join(self.w.storage["mcaml:out"]["line"]))

    def chat(self):
        return list(self.w.chat)

    def state(self):
        w = self.w

        def nbt(v):
            return sim.text(sim._snbt_text(v, " "))
        return {"scores": [w.scores.get(n) for n in SCORES],
                "heap": nbt(w.storage[H]), "j": nbt(w.storage["mcaml:tmp"]["j"]),
                "out": nbt(w.storage["mcaml:out"]), "chat": self.chat()}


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
        # Nobody is online to read chat; a boss bar's name takes the same
        # argument and `bossbar list` shows it.
        self.s.install_functions(
            {n: re.sub(r"tellraw @a ", "bossbar set mcaml:b name ", t)
             for n, t in files.items()})
        self.s.cmd("bossbar remove mcaml:chat")
        self.s.cmd('bossbar add mcaml:b ""')

    def close(self):
        self.s.cmd("bossbar remove mcaml:b")
        if self.started:
            self.s.stop()

    def run(self, fn, scores):
        self.s.cmd('bossbar set mcaml:b name "<none>"')
        for k, v in scores.items():
            self.s.cmd(f"scoreboard players set {k} vars {v}")
        self.s.cmd("function mcaml:" + fn)

    def score(self, name):
        m = re.search(r"has (-?\d+)",
                      self.s.cmd(f"scoreboard players get {name} vars"))
        return int(m.group(1)) if m else None

    def nbt(self, path):
        return self.s.cmd("data get storage " + path).split("contents: ", 1)[-1]

    def last(self):
        """The newest string, read in pieces."""
        path = f"{H} cells[-1].s"
        out = []
        while True:
            at = len(out) * 500
            for end in (f" {at + 500}", ""):
                got = self.s.cmd("data modify storage mcaml:fuzz piece set "
                                 f"string storage {path} {at}{end}")
                if "Modified" in got or "Nothing changed" in got:
                    break
            piece = self.nbt("mcaml:fuzz piece")
            out.append(sim._parse_nbt_value(sim._u16(piece)))
            if not end:
                return sim.text("".join(out))

    def state(self, skip):
        shown = re.search(r"active: \[(.*)\]$", self.s.cmd("bossbar list"),
                          re.S).group(1)
        return {"scores": [self.score(n) for n in SCORES],
                "chat": [] if shown == "<none>" else [shown],
                **{k: self.nbt(p) for k, p in
                   (("heap", H), ("j", "mcaml:tmp j"), ("out", "mcaml:out"))
                   if k not in skip}}


def sendable(x):
    """Lone halves of surrogate pairs arrive over RCON as `?`."""
    if isinstance(x, str):
        return x.encode("utf-8", "replace").decode()
    return [sendable(y) for y in x] if isinstance(x, list) else x


def main():
    ap = argparse.ArgumentParser(description=__doc__.split("\n")[0])
    ap.add_argument("--server", action="store_true")
    ap.add_argument("--mc-version", default="26.3")
    ap.add_argument("--server-root", help="folder of the server installs")
    ap.add_argument("--seed", type=int, default=5)
    ap.add_argument("--costs", action="store_true")
    a = ap.parse_args()
    pairs = make_pairs(a.seed)
    gen = tempfile.mkdtemp(prefix="mcv_strgen_")
    try:
        subprocess.run([GEN, gen], check=True)
        files = {n[:-len(".mcfunction")]:
                 open(os.path.join(gen, n), encoding="utf-8").read()
                 for n in os.listdir(gen) if n.endswith(".mcfunction")}
        shapes = read_shapes(os.path.join(gen, "shapes.txt"))
        prices = dict(line.split("\t") for line in
                      open(os.path.join(gen, "prices.txt")))
    finally:
        shutil.rmtree(gen, ignore_errors=True)
    files = {**files, **SETUP, **setup_files(pairs)}
    literal0 = "".join(bytes.fromhex(p[1:]).decode()
                       for p in dict(shapes)["w_join9"])
    s = Sim(files)
    v = Server(files, a.mc_version, a.server_root) if a.server else None
    both = [b for b in (s, v) if b]
    runs = wrong = differ = parts = 0
    costs = collections.defaultdict(list)
    try:
        for b in both:
            b.run("__strings_init", {n: 0 for n in SCORES})
        pair = None
        for fn, scores, want in plan(pairs, shapes, literal0, a.seed):
            for b in both:
                b.run(fn, {**scores, "$failed": 0, "$budget": 0})
            if fn[0] == "p":
                pair = pairs[int(fn[1:])]
                continue
            runs += 1
            cost = s.w.chain_count - 1          # w_<op> itself
            if s.score("$failed") == 0:
                costs[fn].append(cost)
            # The compiler's price and what loops charged on top cover it
            # (w_eqlit calls obj_cell, which is not the string runtime's).
            paid = int(prices.get(fn, cost)) - s.score("$budget")
            if cost > paid and fn != "w_eqlit" and s.score("$failed") == 0:
                wrong += 1
                print(f"UNDERPRICED {fn} {scores} on {pair!r}: cost {cost}, "
                      f"paid {paid}")
            for w in want:
                if w is FAILED:
                    # fail_<op>'s message names the position in the source
                    got = s.score("$failed"), [
                        "demo.ml:12" in m for m in s.chat()]
                    w = ("$failed", (1, [True]))
                elif w[0][0] == "$":
                    got = s.score(w[0])
                else:
                    got = {"cell": s.last, "chat": s.chat, "line": s.line}[w[0]]()
                if got != w[1]:
                    wrong += 1
                    print(f"WRONG {fn} {scores} on {pair!r}: {w[0]} "
                          f"{got!r}, expected {w[1]!r}")
            if v:
                mine = s.state()
                big = [k for k in ("heap", "j", "out")
                       if len(mine[k].encode("utf-8", "replace")) > RCON_TEXT]
                theirs = v.state(skip=big)
                if "heap" in big:
                    mine["heap"], theirs["heap"] = s.last(), v.last()
                parts += "j" in big
                for k in {"j", "out"} & set(big):
                    del mine[k]
                bad = {k: (sendable(mine[k]), theirs[k]) for k in mine
                       if sendable(mine[k]) != theirs[k]}
                if bad:
                    differ += 1
                    print(f"DIFF {fn} {scores} on {pair!r}:\n  "
                          f"(sim, server) {bad}")
    finally:
        s.close()
        if v:
            v.close()
    if a.costs:
        for fn, c in sorted(costs.items()):
            c.sort()
            print(f"cost {fn:10} min {c[0]:5} median {c[len(c) // 2]:5} "
                  f"max {c[-1]:6} price {prices.get(fn, '-').strip():>4}")
    print(f"strings: {len(pairs)} pairs, {runs} operations, {wrong} wrong"
          + (f", {differ} where the sim differs from {a.mc_version} "
             f"(scratch storage too long to compare in {parts})" if v
             else " (sim only)"))
    return 1 if wrong or differ else 0


if __name__ == "__main__":
    sys.exit(main())
