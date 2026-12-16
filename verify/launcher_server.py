#!/usr/bin/env python3
"""Ground truth for the in-game launcher (pack_datapack.py --launcher):
load a launcher pack on real vanilla servers and drive it.

  python3 verify/launcher_server.py [--mc VERSION ...] [--keep]

For each version: compile scripts/tests/test_launcher.mcaml (small tick
budget so `count_up` yields to later ticks), pack it with --launcher,
install it in the server's world and RESTART the server (dialogs are a
world registry: /reload does not load them, and a malformed one stops the
world from loading), then check

  - the server starts and logs no datapack/function errors;
  - the load tag created the trigger objectives;
  - each entry run through the trigger path (`mcaml`/`mcaml.aK` scores,
    __ui/handle) gives sim.py's result, incl. bool/float conversion and the
    float display string;
  - book lines (parser) run the right call, and reject bad input without
    running anything;
  - a lectern chosen by looking at it ([Use lectern]) runs its book, for
    both a book and quill and a signed book;
  - a run that yields reports "still running", finishes on later ticks,
    and Stop / Restart cancel and re-run it; Restart re-inits storage;
  - on 1.21.6+ (data format >= 80) every dialog is registered.

No player is needed: a marker entity plays the player (`execute as` it),
so `tellraw @s` lines are no-ops; the menu/chat rendering itself is in
tools/MANUAL_TEST.md. Player inventory reads (book/held) can't be tested
without a player either: that path is covered by the manual checklist.
Exit 1 on any failure.
"""
import argparse
import os
import re
import shutil
import subprocess
import sys
import tempfile
import time

HERE = os.path.dirname(os.path.abspath(__file__))
REPO = os.path.dirname(HERE)
sys.path.insert(0, os.path.join(HERE, "server"))
sys.path.insert(0, os.path.join(REPO, "sim"))
import mcserver  # noqa: E402
import sim  # noqa: E402

PACK = "mcaml_launcher_test"
PROGRAM = os.path.join(REPO, "scripts", "tests", "test_launcher.mcaml")
BUDGET = {"MCAML_TICK_COMMANDS": "300"}
P = "@e[type=minecraft:marker,tag=mcaml_test,limit=1]"
DEFAULT_VERSIONS = ["26.3", "1.21.11", "1.21.6", "1.21.5", "1.21.4"]


def stop(server):
    """Stop the server and wait until its process is gone. Server.stop
    alone is not enough here: this script restarts servers it started
    itself, and an exited child stays a zombie (alive to os.kill(pid, 0),
    so the next start() would try to reuse it) until it is reaped."""
    pid = server._pid()
    if server.rcon is None and pid:
        try:
            server._connect()
        except RuntimeError:
            pass
    if server.rcon:
        try:
            server.rcon.cmd("stop")
        except OSError:
            pass
        server.rcon.close()
        server.rcon = None
    if not pid:
        return
    for _ in range(120):
        try:
            done, _status = os.waitpid(pid, os.WNOHANG)   # our child: reap it
            if done:
                return
        except ChildProcessError:                         # not ours
            try:
                os.kill(pid, 0)
            except OSError:
                return
        time.sleep(0.5)
    try:
        os.killpg(pid, 9)
        os.waitpid(pid, 0)
    except OSError:
        pass


def compile_and_pack(work):
    build = os.path.join(work, "build")
    env = dict(os.environ, **BUDGET)
    r = subprocess.run([os.path.join(REPO, "_build/default/src/main.exe"),
                        PROGRAM, "-o", build], env=env, capture_output=True,
                       text=True)
    if r.returncode:
        sys.exit(f"compile failed: {r.stderr}")
    pack = os.path.join(work, "pack")
    r = subprocess.run([sys.executable, os.path.join(REPO, "tools/pack_datapack.py"),
                        "--input", build, "--name", PACK, "--output", pack + "/",
                        "--launcher"], capture_output=True, text=True)
    if r.returncode:
        sys.exit(f"pack failed: {r.stderr}")
    return build, pack


def sim_ret(build, fn, args):
    sim.DIR = build
    w = sim.World()
    for k, v in enumerate(args):
        w.scores[f"param_{k}"] = v
    sim.run_function(w, fn)
    return w.scores.get("$ret")


class Run:
    def __init__(self, version, build, pack):
        self.version = version
        self.build = build
        self.fails = []
        self.s = mcserver.Server(version)
        dp = os.path.join(self.s.dir, "world", "datapacks")
        # A pack left over from an aborted run could keep the world from
        # loading at all.
        stop(self.s)
        shutil.rmtree(os.path.join(dp, PACK), ignore_errors=True)
        self.s.start()
        self.fmt = mcserver.data_pack_format(version)
        stop(self.s)
        # The harness's own pack defines mcaml: functions too: park it
        # outside datapacks/ for the run (restore() puts it back).
        self.parked = os.path.join(self.s.dir, mcserver.PACK + ".parked")
        self.harness_pack = os.path.join(dp, mcserver.PACK)
        if os.path.isdir(self.harness_pack):
            shutil.rmtree(self.parked, ignore_errors=True)
            shutil.move(self.harness_pack, self.parked)
        shutil.rmtree(os.path.join(dp, PACK), ignore_errors=True)
        shutil.copytree(pack, os.path.join(dp, PACK))
        self.log = os.path.join(self.s.dir, "stdout.log")
        try:
            os.remove(self.log)
        except FileNotFoundError:
            pass
        self.s = mcserver.Server(version)
        try:
            self.s.start()
        except Exception:
            stop(self.s)
            shutil.rmtree(os.path.join(dp, PACK), ignore_errors=True)
            self.restore()
            raise

    # -- helpers
    def cmd(self, c):
        return self.s.cmd(c)

    def get(self, name, obj="vars"):
        out = self.cmd(f"scoreboard players get {name} {obj}")
        m = re.search(r" has (-?\d+) \[", out)
        return int(m.group(1)) if m else None

    def check(self, what, ok, detail=""):
        print(f"  {'ok  ' if ok else 'FAIL'} {what}" + (f"  ({detail})" if detail and not ok else ""))
        if not ok:
            self.fails.append(what)

    def trigger(self, code, *args):
        for k, v in enumerate(args):
            self.cmd(f"scoreboard players set {P} mcaml.a{k} {v}")
        self.cmd(f"scoreboard players set {P} mcaml {code}")
        self.cmd(f"execute as {P} at @s run function mcaml:__ui/handle")

    def book(self, text):
        q = text.replace("\\", "\\\\").replace('"', '\\"').replace("\n", "\\n")
        self.cmd(f'data modify storage mcaml:ui s set value "{q}"')
        self.cmd(f"execute as {P} at @s run function mcaml:__ui/parse/line")

    def storage(self, path):
        out = self.cmd(f"data get storage mcaml:ui {path}")
        m = re.search(r"contents: (.*)$", out)
        return m.group(1) if m else None

    # -- the checks
    def go(self):
        text = open(self.log).read()
        errs = [l for l in text.splitlines()
                if re.search(r"ERROR|Failed to|Couldn't|Exception|safeMode", l)]
        self.check("server starts, no datapack errors in the log", not errs,
                   "; ".join(errs[:3]))
        self.check("pack enabled", f"file/{PACK}" in self.cmd("datapack list enabled"))
        # The load tag runs on the first tick after startup.
        objs = self.cmd("scoreboard objectives list")
        self.check("load tag created the trigger objectives",
                   all(f"[{o}]" in objs for o in ("MCaml", "mcaml.a0", "mcaml.a2")),
                   objs[:200])
        # The server starts frozen; a chunk just force-loaded only holds
        # entities once the world has ticked.
        self.cmd("forceload add -16 -16 15 15")
        self.cmd("tick step 5")
        time.sleep(1)
        self.cmd("kill @e[type=minecraft:marker]")
        self.cmd("summon minecraft:marker 0.5 -60 -2.5 {Tags:[\"mcaml_test\"],"
                 "Rotation:[0f,0f]}")
        self.cmd("tick step 1")
        time.sleep(0.5)
        self.cmd("tick freeze")
        self.check("stand-in player (marker) exists",
                   "Found 1" in self.cmd(f"execute if entity {P}")
                   or "passed" in self.cmd(f"execute if entity {P}"))

        entries = ["fib", "add3", "is_even", "pick", "scale", "answer", "shout",
                   "count_up"]
        code = {n: 100 + i for i, n in enumerate(entries)}

        def runs(label, trig_args, fn, sim_args, want_ret=None):
            self.cmd("scoreboard players set $ui_ret vars -12345")
            self.trigger(code[fn], *trig_args)
            want = sim_ret(self.build, fn, sim_args) if want_ret is None else want_ret
            got = self.get("$ui_ret")
            self.check(f"{label} = {want}", got == want and self.get("$ui_status") == 1,
                       f"got {got}, status {self.get('$ui_status')}")

        runs("trigger fib(10)", [10], "fib", [10])
        runs("trigger add3(4, -9, 100)", [4, -9, 100], "add3", [4, -9, 100])
        runs("trigger is_even(7)", [7], "is_even", [7])
        runs("trigger pick(5→true, 3, 8)", [5, 3, 8], "pick", [1, 3, 8])
        runs("trigger scale(2.0, 3)", [2, 3], "scale", [2 * 65536, 3])
        self.check('float shown as "6.2500"', self.storage("f.s") == '"6.2500"',
                   self.storage("f.s"))
        runs("trigger scale(-1.0, 1)", [-1, 1], "scale", [-65536, 1])
        self.check('float shown as "-0.7500"', self.storage("f.s") == '"-0.7500"',
                   self.storage("f.s"))
        runs("trigger answer()", [], "answer", [])
        self.trigger(code["shout"], 3)
        self.check("trigger shout(3) (unit) finishes",
                   self.get("$ui_status") == 1 and self.get("$ui_last") == code["shout"])

        def book(label, line, fn=None, args=None):
            self.cmd("scoreboard players set $ui_ret vars -12345")
            self.cmd("scoreboard players set $ui_last vars 0")
            self.book(line)
            got = self.get("$ui_ret")
            if fn is None:
                self.check(f"book {line!r} rejected ({label})",
                           got == -12345 and self.get("$ui_last") == 0,
                           f"ret {got}, last {self.get('$ui_last')}")
            else:
                want = sim_ret(self.build, fn, args)
                self.check(f"book {line!r} = {want}",
                           got == want and self.get("$ui_last") == code[fn],
                           f"got {got}")

        book("", "fib 12", "fib", [12])
        book("", "  add3 1,2 , 3  ", "add3", [1, 2, 3])
        book("", "pick(true, 7, 9)", "pick", [1, 7, 9])
        book("", "pick false 7 9", "pick", [0, 7, 9])
        book("", "add3 -2147483648 0 -1", "add3", [-2147483648, 0, -1])
        book("", "answer", "answer", [])
        book("", '"fib 7"', "fib", [7])
        book("", "scale 2 3", "scale", [2 * 65536, 3])
        if self.fmt >= 71:
            book("", "fib\n9", "fib", [9])
        book("missing value", "fib")
        book("not an int", "fib x")
        book("not an int", "fib 1.5")
        book("overflow", "fib 99999999999")
        book("bool", "pick maybe 1 2")
        book("too many values", "fib 1 2")
        book("unknown program", "nope 3")
        book("bad name", "Fib 3")
        book("not offered (list param)", "length 3")
        book("empty page", "   ")
        self.check("unknown program leaves $ui_found = 0",
                   (self.book("nope 1"), self.get("$ui_found"))[1] == 0)

        # Lectern: choose it by looking at it, then run its book. (Clear the
        # spot first: setblock onto an identical block state is a no-op, and
        # the world keeps the lectern from an earlier run.)
        self.cmd("setblock 0 -60 0 minecraft:air")
        self.cmd("setblock 0 -60 0 minecraft:lectern[has_book=true]{Book:{id:"
                 "\"minecraft:writable_book\",count:1,components:{"
                 "\"minecraft:writable_book_content\":{pages:[\"fib 11\"]}}}}")
        self.cmd("data remove storage mcaml:ui lectern")
        self.trigger(6)
        lec = self.storage("lectern")
        self.check("[Use lectern] finds the lectern looked at",
                   lec is not None and re.sub(r"\s", "", lec) == "{x:0,y:-60,z:0}", lec)
        self.cmd("scoreboard players set $ui_ret vars -12345")
        self.trigger(5)
        self.check("[Run lectern] runs its book: fib 11 = 89", self.get("$ui_ret") == 89,
                   self.get("$ui_ret"))
        self.cmd("setblock 0 -60 0 minecraft:air")
        # Signed-book pages are text components: before 1.21.5 a JSON string
        # (plain text keeps its quotes), from 1.21.5 SNBT (a plain string).
        page = "'\"is_even 4\"'" if self.fmt < 71 else '"is_even 4"'
        self.cmd("setblock 0 -60 0 minecraft:lectern[has_book=true]{Book:{id:"
                 "\"minecraft:written_book\",count:1,components:{"
                 "\"minecraft:written_book_content\":{title:\"t\",author:\"a\","
                 f"pages:[{page}]}}}}}}}}")
        self.cmd("scoreboard players set $ui_ret vars -12345")
        self.trigger(5)
        self.check("[Run lectern] with a signed book: is_even 4 = 1",
                   self.get("$ui_ret") == 1, self.get("$ui_ret"))

        # Multi-tick run: still running, then finishes; stop; restart.
        n = 3000
        self.trigger(code["count_up"], n, 0)
        self.check("count_up(3000, 0) reports still running",
                   self.get("$ui_status") == 2, self.get("$ui_status"))
        self.cmd("tick unfreeze")
        t0 = time.time()
        while time.time() - t0 < 30:
            self.trigger(1)                # menu: probes whether it finished
            if self.get("$ui_status") == 1:
                break
            time.sleep(0.2)
        self.cmd("tick freeze")
        self.check("... and finishes on later ticks (menu probe)",
                   self.get("$ui_status") == 1 and self.get("$ret") == n * (n + 1) // 2,
                   f"status {self.get('$ui_status')}, $ret {self.get('$ret')}")
        self.trigger(code["count_up"], 200000, 0)
        self.check("count_up(200000, 0) running", self.get("$ui_status") == 2)
        self.trigger(2)
        self.cmd("execute store result score $ui_pend vars run schedule clear "
                 "mcaml:count_up")
        self.check("[Stop] cancels it", self.get("$ui_status") == 3
                   and self.get("$ui_pend") == 0, f"status {self.get('$ui_status')}")
        self.cmd("data modify storage mcaml:stk frames set value [1, 2]")
        self.trigger(3)
        self.check("[Restart] re-runs it (running again)", self.get("$ui_status") == 2
                   and self.get("$ui_l0") == 200000)
        self.check("[Restart] re-ran init (frames emptied)",
                   re.sub(r"\s", "", self.cmd("data get storage mcaml:stk frames"))
                   .endswith(":[]"), self.cmd("data get storage mcaml:stk frames"))
        self.trigger(2)
        self.trigger(code["fib"], 15)
        self.trigger(3)
        self.check("[Restart] after a quick run repeats it: fib 15 = 610",
                   self.get("$ui_ret") == 610 and self.get("$ui_status") == 1)

        if self.fmt >= 80:
            missing = []
            dialogs = ["main"] + [e for e in entries if e != "answer"]
            for d in dialogs:
                out = self.cmd('tellraw @a {text:"x",click_event:{action:'
                               f'"show_dialog",dialog:"mcaml:launcher/{d}"}}}}')
                if "No player" not in out:
                    missing.append(f"{d}: {out[:80]}")
            self.check(f"{len(dialogs)} dialogs registered", not missing,
                       "; ".join(missing[:3]))
        return self.fails

    def restore(self):
        if os.path.isdir(self.parked) and not os.path.exists(self.harness_pack):
            shutil.move(self.parked, self.harness_pack)


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--mc", action="append", help="version(s); default: "
                    + " ".join(DEFAULT_VERSIONS))
    ap.add_argument("--keep", action="store_true",
                    help="leave the servers running")
    a = ap.parse_args()
    work = tempfile.mkdtemp(prefix="mcaml_launcher_")
    bad = 0
    try:
        build, pack = compile_and_pack(work)
        for v in a.mc or DEFAULT_VERSIONS:
            print(f"== {v}")
            r = Run(v, build, pack)
            print(f"   (data format {r.fmt})")
            try:
                fails = r.go()
            except Exception as e:
                print(f"  FAIL {type(e).__name__}: {str(e)[-1500:]}")
                fails = ["exception"]
            finally:
                dp = os.path.join(r.s.dir, "world", "datapacks", PACK)
                if not a.keep:
                    stop(r.s)
                    shutil.rmtree(dp, ignore_errors=True)
                    r.restore()
            bad += len(fails)
    finally:
        shutil.rmtree(work, ignore_errors=True)
    print(f"{bad} failure(s)")
    return 1 if bad else 0


if __name__ == "__main__":
    sys.exit(main())
