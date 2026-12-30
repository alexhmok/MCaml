#!/usr/bin/env python3
"""Compiled programs on a vanilla server: strings, printing, mutable data.

Runs scripts/tests/test_strings.mcaml (the chat must be OCaml's output) and
the programs of tools/test_strings.py, failures included, and
scripts/tests/test_mutable.mcaml (the results must be OCaml's), under a few
builds.

    python3 verify/strings/suite_server.py [--mc-version 26.3]
                                           [--server-root DIR] [--builds a,b]
                                           [--only strings|mutable]

Nobody is online to read chat, so each `tellraw` instead stores its message,
and a helper gives it to a boss bar of its own, whose name the server shows
as chat would. The command limit is vanilla's 65536.
"""
import argparse
import os
import re
import sys
import tempfile
import time

HERE = os.path.dirname(os.path.abspath(__file__))
REPO = os.path.dirname(os.path.dirname(HERE))
for d in ("tools", "sim", os.path.join("verify", "server")):
    sys.path.insert(0, os.path.join(REPO, d))
import mcserver  # noqa: E402
import sim_check_mutable as mutable  # noqa: E402
import sim_check_strings as ocaml  # noqa: E402
import test_strings as own  # noqa: E402

LOG = "mcaml:chatlog"
HELPERS = {
    "zz_push": f"execute if data storage {LOG} c run function mcaml:zz_add "
               f"with storage {LOG}\n",
    "zz_add": f'$bossbar add mcaml:m$(k) ""\n'
              f"$bossbar set mcaml:m$(k) name $(c)\n"
              f"data remove storage {LOG} c\n"
              f"scoreboard players add $zz vars 1\n"
              f"execute store result storage {LOG} k int 1 run "
              "scoreboard players get $zz vars\n"}


def capture(text):
    out = []
    for line in text.splitlines():
        if "tellraw @a " in line and not line.startswith("#"):
            line = line.replace("tellraw @a ", f"data modify storage {LOG} c set value ")
            out += [line, "function mcaml:zz_push"]
        else:
            out.append(line)
    return "\n".join(out) + "\n"


class Runner:
    def __init__(self, version):
        self.s = mcserver.Server(version)
        self.started = self.s._pid() is None
        self.s.start()
        self.s.cmd("tick unfreeze")
        self.s.cmd("tick rate 200")
        self.shown = 0
        self.clear(100)         # an interrupted run's; the world keeps them

    def clear(self, n):
        for k in range(n):
            self.s.cmd(f"bossbar remove mcaml:m{k}")

    def close(self):
        self.clear(self.shown)
        self.s.cmd("gamerule max_command_sequence_length 2147483647")
        self.s.cmd("tick rate 20")
        self.s.cmd("tick freeze")
        if self.started:
            self.s.stop()

    def score(self, name):
        m = re.search(r"has (-?\d+)",
                      self.s.cmd(f"scoreboard players get {name} vars"))
        return int(m.group(1)) if m else None

    def install(self, folder):
        files = dict(HELPERS)
        for at, _, names in os.walk(folder):
            for n in names:
                if n.endswith(".mcfunction"):
                    path = os.path.join(at, n)
                    with open(path, encoding="utf-8") as f:
                        name = os.path.relpath(path, folder)[:-len(".mcfunction")]
                        files[name] = f.read() if name.endswith("__busy") \
                            else capture(f.read())
        self.s.cmd("gamerule max_command_sequence_length 65536")
        self.s.install_functions(files)
        self.s.cmd("scoreboard players reset * vars")
        for sid in ("sched", "stk", "tmp", "objpool", "out", "rt", "heap"):
            for key in ("U", "R", "frames", "args", "j", "cells", "line", "cell", "lits"):
                self.s.cmd(f"data remove storage mcaml:{sid} {key}")
        self.s.cmd("data modify storage mcaml:stk frames set value []")
        self.s.cmd("scoreboard players set $c256 vars 256")
        self.clear(self.shown)
        self.shown = 0
        self.s.cmd("scoreboard players set $zz vars 0")
        self.s.cmd(f"data modify storage {LOG} k set value 0")
        return self.run("__globals_init")

    def run(self, fn):
        """The chat of a run, all its ticks."""
        self.s.cmd("function mcaml:" + fn)
        end = time.time() + 120
        while self.score("$busy") == 1:
            if time.time() > end:
                return ["<still running>"]
            time.sleep(0.02)
        first, self.shown = self.shown, self.score("$zz")
        return [re.match(r"Custom bossbar \[(.*)\] has a value of", self.s.cmd(
                    f"bossbar get mcaml:m{k} value"), re.S).group(1)
                for k in range(first, self.shown)]

    def left(self):
        """What must be gone after a run: (cells but literals, open text)."""
        def size(path):
            self.s.cmd("scoreboard players set $zn vars 0")
            self.s.cmd("execute store result score $zn vars run "
                       "data get storage " + path)
            return self.score("$zn")
        cells = size("mcaml:objpool cells")
        return cells and cells - size("mcaml:rt lits"), size("mcaml:out line")


def main():
    ap = argparse.ArgumentParser(description=__doc__,
                                 formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("--mc-version", default=mcserver.VERSION)
    ap.add_argument("--server-root", help="folder of the server installs")
    ap.add_argument("--builds", default="default,O0,outline+nested,cuts 4,heap refs")
    ap.add_argument("--only", choices=["strings", "mutable"])
    a = ap.parse_args()
    if a.server_root:
        mcserver.ROOT = os.path.abspath(a.server_root)
    why = mcserver.unavailable(a.mc_version)
    if why:
        sys.exit(why)
    r, bad, checks = Runner(a.mc_version), 0, 0

    def check(what, got, want):
        nonlocal bad, checks
        checks += 1
        if got != want:
            bad += 1
            print(f"FAIL {what}:\n  got  {got!r}\n  want {want!r}", flush=True)

    def strings(build):
        with tempfile.TemporaryDirectory(prefix="mcstr_") as out:
            err = own.compile_src(ocaml.SOURCE, out, own.CONFIGS[build])
            assert err is None, err
            want = ocaml.expected()
            got = r.install(out)
            check(f"{build}, at load", "\n".join(got) + "\n",
                  want["t_hello"] + want["t_literals"])
            for name, text in want.items():
                check(f"{build}, {name}", "\n".join(r.run(name)) + "\n", text)
                check(f"{build}, {name}, left", r.left(), (0, 0))
        for name, src, entry, chat, ret in own.PROGRAMS:
            with tempfile.TemporaryDirectory(prefix="mcstr_") as out:
                path = os.path.join(out, "p.mcaml")
                with open(path, "w", encoding="utf-8") as f:
                    f.write(src)
                err = own.compile_src(path, out, own.CONFIGS[build])
                assert err is None, err
                r.install(out)
                for again in (1, 2):
                    what = f"{build}, {name}, run {again}"
                    check(what, r.run(entry), own.of_run(chat, again))
                    check(what + ", left", r.left(), (0, 0))
                    check(what + ", $ret", r.score("$ret"), own.of_run(ret, again))

    def refs(build):
        with tempfile.TemporaryDirectory(prefix="mcstr_") as out:
            err = own.compile_src(mutable.SOURCE, out, own.CONFIGS[build])
            assert err is None, err
            r.install(out)
            with open(mutable.SOURCE, encoding="utf-8") as f:
                names = re.findall(r"^let (t_\w+) \(\)", f.read(), re.M)
            for name in names:
                r.run(name)
                check(f"{build}, {name}", r.score("$ret"), mutable.WANT[name])
                check(f"{build}, {name}, left", r.left()[0], 0)
            chat = r.run("failed_run")
            check(f"{build}, failed_run", len(chat), 1)
            table = r.s.cmd("data get storage mcaml:objpool cells[0].a")
            check(f"{build}, table after failed_run",
                  table.split(": ", 1)[-1].strip(), "[10, 22, 31]")

    try:
        for build in a.builds.split(","):
            if a.only != "mutable":
                strings(build)
            if a.only != "strings":
                refs(build)
            print(f"{build}: done", flush=True)
    finally:
        r.close()
    print(f"suite_server {a.mc_version}: {checks} checks, {bad} failed")
    return 1 if bad else 0


if __name__ == "__main__":
    sys.exit(main())
