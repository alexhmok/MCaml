#!/usr/bin/env python3
"""Scripted sessions for tools/repl.py (PRODUCTION_PLAN 6e).

Each session is fed to the REPL on stdin (non-TTY: no prompts) and its
stdout is compared line by line with the expected transcript. A line
ending in `...` only has to match as a prefix.

    python3 tools/test_repl.py             # sim backend, and what of the
                                           # --server backend needs no server
    python3 tools/test_repl.py --server [--mc-version V]
                                           # the sessions on a real server

An expected line written as a pair is (sim backend, server backend); None
means the backend prints no such line. Without a real server, the server
backend runs the sessions against FakeServer: mcserver.Server's interface
over sim.py. That covers the waiting, clearing and log reading, not
vanilla's behaviour.
"""
import argparse
import io
import json
import os
import subprocess
import sys
import tempfile

REPO = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
LEGACY = os.environ.get("MCAML_YIELD_UNWIND") == "0"
REPL = os.path.join(REPO, "tools", "repl.py")

LIB = """\
let triple (x : int) : int = 3 * x
let base = [| 100 |]
"""

# (name, extra argv, stdin, expected stdout lines)
SESSIONS = [
    ("values", [], """\
1 + 2
(0 - 7) / 2
3 < 4
1.5 +. 2.25
()
[1; 2; 3]
(1, true)
""", [
        "- : int = 3",
        "- : int = -4",
        "- : bool = true",
        "- : float = 3.75",
        "- : int list = <not shown: heap value>",
        "- : (int * bool) = <not shown: heap value>",
    ]),
    ("definitions", [], """\
let sq (x : int) : int =
  x * x
sq 7
let k = [| 5; 6 |]
sq k.(0) + k.(1)
type shape = Point
  | Circle of int
match Circle 3 with
| Point -> 0
| Circle r -> r * 10
let sq (x : int) : int = x * x * x
sq 2
:type sq 2 > 1
:type (1, sq 2)
:defs
""", [
        "defined sq",
        "- : int = 49",
        "defined k",
        "- : int = 31",
        "defined shape",
        "- : int = 30",
        "defined sq",              # replaces the first sq in place
        "- : int = 8",
        "- : bool",
        "- : (int * int)",
        "let sq (x : int) : int = x * x * x",
        "let k = [| 5; 6 |]",
        "type shape = Point",
        "  | Circle of int",
    ]),
    ("output", [], """\
cmd! "say hello"
cmd! "tellraw @a {{\\"text\\":\\"hi there\\"}}"; 42
let rec sum_to (n : int) (acc : int) : int = if n <= 0 then acc else sum_to (n - 1) (acc + n)
sum_to 1000 0
let rec count (n : int) (acc : int) : int = if n = 0 then acc else count (n - 1) (acc + 1)
count 30000 0
""", [
        "[say] hello",
        ("[tellraw] hi there", None),
        (None, "(note: tellraw output goes to players only; ..."),
        "- : int = 42",
        "defined sum_to",
        "- : int = 500500",
        "defined count",
        "(note: yielded across ...",
        "- : int = 30000",
    ]),
    # Errors are located in the REPL input that holds them; a failed
    # definition is not added, and the session goes on.
    ("errors", [], """\
let good (x : int) : int = x + 1
let rec bad (x : int) : int =
  let y = x in
  y + true
bad 1
let x = 1 in
x + true
good (undefined_fn 1)
good 1
:reset
good 1
""", [
        "defined good",
        "<input 2>:3:5: Type Error: Type mismatch in binary operation "
        "(left operand: int, right operand: bool)",
        "<input 3>:1:1: Type Error: unbound function 'bad'",
        "<input 4>:2:3: Type Error: Type mismatch in binary operation "
        "(left operand: int, right operand: bool)",
        "<input 5>:1:7: Type Error: unbound function 'undefined_fn'",
        "- : int = 2",
        "definitions cleared",
        "<input 7>:1:1: Type Error: unbound function 'good'",
    ]),
    # :load / --include, and :reset keeps --include files.
    ("load", ["--include", "{lib}"], """\
triple(base.(0))
:load {lib2}
quad(2) + triple(1)
:reset
triple(1)
quad(1)
:quit
1 + 1
""", [
        "- : int = 300",
        "included {lib2}",
        "- : int = 11",
        "definitions cleared",
        "- : int = 3",
        "<input 4>:1:1: Type Error: unbound function 'quad'",
    ]),
    # Runaway expressions stop: chain limit, tick limit, deep recursion.
    ("limits", ["--chain-limit", "500", "--max-ticks", "3"], """\
let rec f (n : int) : int = if n = 0 then 0 else 1 + f (n - 1)
f 10
f 1000
let rec loop (n : int) : int = loop (n + 1)
loop 0
1 + 1
""", [
        "defined f",
        "- : int = 10",
        ("error: maxCommandChainLength 500 exceeded in ...",
         "error: maxCommandChainLength 500 exceeded; evaluation stopped"),
        "defined loop",
        ("error: maxCommandChainLength 500 exceeded in ...",
         "error: maxCommandChainLength 500 exceeded; evaluation stopped"),
        "- : int = 2",
    ]),
    ("ticks", ["--max-ticks", "3"], """\
let rec loop (n : int) : int = loop (n + 1)
loop 0
""", [
        "defined loop",
        "error: still running after 3 ticks (--max-ticks); evaluation stopped",
    ]),
    # Every input starts from the same state, also after one that was
    # stopped while paused; a pause inside a caller resumes the caller.
    ("state", ["--max-ticks", "40"], """\
let g = [| 1; 2 |]
let rec bump () : int = g.(0) <- g.(0) + 10; g.(0)
bump ()
bump ()
let rec count (n : int) (acc : int) : int = if n = 0 then acc else count (n - 1) (acc + 1)
count 1000000 0
let a = count 30000 0 in cmd! "say between"; let b = count 30000 5 in a + b
bump ()
let later () : unit = cmd! "say later"
cmd! "schedule function mcaml:later 1t"; 7
""", [
        "defined g",
        "defined bump",
        "- : int = 11",
        "- : int = 11",
        "defined count",
        "error: still running after 40 ticks (--max-ticks); evaluation stopped",
        "[say] between",
        "(note: yielded across ...",
        # The legacy scheduler's yield returns to the caller early.
        "- : int = " + ("30005" if LEGACY else "60005"),
        "- : int = 11",
        "defined later",
        "[say] later",
        "(note: yielded across 1 tick(s); ...",
        "- : int = 7",
    ]),
]

# On the real server only: what neither the sim nor FakeServer models.
STOPPED = "error: an assertion failed; evaluation stopped"
SESSIONS.append(
    ("statements and assertions", [], """\
let f x =
  assert (x > 0);
  x * 2

let () = cmd! "say hi"
let _ = f 3
f 4
1 + f 0
let () = assert (1 = 2)
let () = 5
not (1 <> 2)
""",
     ["defined f",
      "[say] hi",
      (None, "(note: tellraw output goes to players only; ..."),
      "- : int = 8",
      ("[tellraw] [MCaml] Assertion failed: <input 1>:2", None),
      # The legacy scheduler only leaves the function that asserts.
      "- : int = 0" if LEGACY else STOPPED,
      ("[tellraw] [MCaml] Assertion failed: <input 6>:1", None),
      None if LEGACY else STOPPED,
      "<input 7>:1:1: Type Error: this must be of type unit (got int, expected unit)",
      "- : bool = false"]))

SESSIONS.append(
    ("strings", [], """\
let greet (name : string) : string = "Hello, " ^ name ^ "!"
greet "World"
'x'
(greet "a\\"b\\\\").[7]
String.make 3 (greet "zed").[7] ^ "\\n\\233"
let c = 'a' in if c = 'b' then "no" else ""
print_endline (greet "you")
[greet "you"]
"abc".[3]
""",
     ["defined greet",
      '- : string = "Hello, World!"',
      "- : char = 'x'",
      (None, "(note: tellraw output goes to players only; ..."),
      "- : char = 'a'",
      '- : string = "zzz\\n\u00e9"',
      '- : string = ""',
      ("[tellraw] Hello, you!", None),
      "- : string list = <not shown: heap value>",
      ("[tellraw] [MCaml] <input 9>:1: position 3 is outside the string "
       "(length 3)", None),
      "- : char = '\\000'" if LEGACY else STOPPED]))

SERVER_SESSIONS = [
    ("vanilla", [], """\
cmd! "bogus command"; 3
let rec tick () : unit = cmd! "say t"; cmd! "execute unless score $n vars matches 2.. run schedule function mcaml:tick 3t"; cmd! "scoreboard players add $n vars 1"
tick ()
cmd! "data modify storage other:id k set value {{a:1}}"; cmd! "summon marker"
cmd! "execute if data storage other:id k run say stale storage"; cmd! "execute if entity @e[type=marker] run say stale entity"; 1
""", [
        "error: Minecraft {mc} rejects mcaml:__repl_eval, line 1 "
        "`bogus command`: ...",
        "defined tick",
        "[say] t", "[say] t", "[say] t",
        "(note: yielded across 6 tick(s); ...",
        "- : int = 1",
    ]),
]


def compare(name, got, expected, server: bool, subst) -> list:
    expected = [e[server] if isinstance(e, tuple) else e for e in expected]
    expected = [e.format(**subst) for e in expected if e is not None]
    for i in range(max(len(got), len(expected))):
        g = got[i] if i < len(got) else "<missing>"
        e = expected[i] if i < len(expected) else "<none>"
        ok = (g.startswith(e[:-3]) if e.endswith("...") else g == e)
        if not ok:
            return [f"{name}: line {i + 1}: got {g!r}, want {e!r}"]
    return []


def run_session(name, argv, stdin, expected, subst, server=()) -> list:
    argv = [a.format(**subst) for a in argv] + list(server)
    r = subprocess.run([sys.executable, REPL] + argv,
                       input=stdin.format(**subst),
                       capture_output=True, text=True, timeout=600)
    fails = []
    if r.returncode != 0:
        fails.append(f"{name}: exit {r.returncode}: {r.stderr.strip()[-500:]}")
    return fails + compare(name, r.stdout.splitlines(), expected,
                           bool(server), subst)


class FakeServer:
    """The commands repl_server.py sends, answered by a sim.World."""

    def __init__(self, sim, work):
        self.sim = sim
        self.dir = work
        self.fns = os.path.join(work, "fns")
        self.now = 1000                 # game time
        self.events: dict = {}          # function -> game time it fires at
        self.w = sim.World()
        self.rcon = None
        self.log("server up")

    def log(self, text):
        with open(os.path.join(self.dir, "stdout.log"), "a") as f:
            f.write(f"[00:00:00] [Server thread/INFO]: {text}\n")

    def install_functions(self, files):
        for name, text in files.items():
            path = os.path.join(self.fns, name + ".mcfunction")
            os.makedirs(os.path.dirname(path), exist_ok=True)
            with open(path, "w") as f:
                f.write(text)

    def call(self, fn):
        w = self.w
        self.sim.DIR = self.fns
        self.sim.run_function(w, fn)
        for text in w.say:
            self.log(f"[Not Secure] [Rcon] {text}")
        if w.chain_aborts:
            self.log("Command execution stopped due to limit (executed …)")
        for f in w.scheduled:
            self.events[f"mcaml:{f}"] = self.now + 1
        w.say.clear(), w.chain_aborts.clear(), w.scheduled.clear()

    def cmd(self, c):
        w, a = self.w, c.split()
        if a[0] == "say":
            self.log(f"[Not Secure] [Rcon] {c[4:]}")
        elif c.startswith("scoreboard players reset *"):
            w.scores.clear()
        elif c.startswith("scoreboard players set"):
            w.scores[a[3]] = int(a[5])
        elif c.startswith("scoreboard players get"):
            v = w.scores.get(a[3])
            return "none is set" if v is None else f"{a[3]} has {v} [vars]"
        elif c == "time query gametime":
            return f"The time is {self.now}"
        elif c == "tick step 1":
            self.now += 1
            for f in [f for f, t in self.events.items() if t <= self.now]:
                del self.events[f]
                self.call(f.partition(":")[2])
        elif c.startswith("schedule clear"):
            return ("Removed 1 schedules" if self.events.pop(a[2], None)
                    else "There are no schedules")
        elif c.startswith("schedule function"):
            self.events[a[2]] = self.now + int(a[3][:-1])
        elif a[0] == "function":
            self.call(a[1].partition(":")[2])
        elif a[0] == "gamerule":
            w.chain_limit = int(a[2])
            return "Gamerule is now set to"
        elif c.startswith("data get storage") and len(a) > 4:
            v = self.sim.storage_get(w, a[3], a[4])
            return ("Found no elements" if v is None else
                    f"Storage {a[3]} has the following contents: "
                    + json.dumps(str(v), ensure_ascii=False))
        elif c.startswith("data get storage"):
            return f"Storage has: {json.dumps(w.storage.get(a[3], {}))}"
        elif c.startswith("data remove storage"):
            w.storage.get(a[3], {}).pop(a[4].strip('"'), None)
        elif a[0] in ("scoreboard", "kill"):
            self.sim._exec_line(w, c, 0)
        else:
            raise AssertionError(f"FakeServer: {c}")
        return ""


def fake_server_tests(subst) -> list:
    """The server backend without a server."""
    sys.path[:0] = [os.path.join(REPO, "tools"), os.path.join(REPO, "sim")]
    import repl
    import repl_server
    import sim
    fails = []
    for name, argv, stdin, expected in SESSIONS:
        opt = dict(zip(argv[::2], argv[1::2]))
        ticks = int(opt.get("--max-ticks", 100))
        with tempfile.TemporaryDirectory(prefix="mcaml_repl_fake_") as work:
            backend = repl_server.ServerBackend(
                "fake", int(opt.get("--chain-limit", 10_000_000)), ticks, 60,
                server=FakeServer(sim, work))
            out = io.StringIO()
            r = repl.Repl(os.path.join(REPO, "mcaml"), None, ticks, out=out,
                          server=backend)
            try:
                if "--include" in opt:
                    p = opt["--include"].format(**subst)
                    r.base_defs.append(repl.Definition(f'include "{p}"', p, 1))
                r.loop(io.StringIO(stdin.format(**subst)))
            finally:
                r.close()
            fails += compare(f"fake server: {name}",
                             out.getvalue().splitlines(), expected, True, subst)
    keys = repl_server.top_keys(
        '{a: 1, "b c": {x: 2, y: [1, 2]}, d: "q:, {", e: [I; 1, 2]}')
    if keys != ["a", '"b c"', "d", "e"]:
        fails.append(f"top_keys: {keys}")
    log = ("x\n[1] [W/ERROR]: Failed to load function mcaml:f/call1\n"
           "Caused by: E: Whilst parsing command on line 2: Unknown thing\n")
    bad = repl_server.ServerBackend.rejected(log, {"f/call1": "say a\nboo\n"})
    if bad != ["mcaml:f/call1, line 2 `boo`: Unknown thing"]:
        fails.append(f"rejected: {bad}")
    # No Java / no jar: exit 2, a message naming it, nothing downloaded.
    for env, argv, want in (
            ({"MCVERIFY_JAVA": "/nonexistent/java"}, [], "no working Java at"),
            ({"MCVERIFY_JAVA": "true"}, ["--mc-version", "0.0-none"],
             "the Minecraft 0.0-none server jar is not in")):
        p = subprocess.run([sys.executable, REPL, "--server"] + argv,
                           input="1\n", capture_output=True, text=True,
                           timeout=60, env={**os.environ, **env})
        if p.returncode != 2 or want not in p.stderr or p.stdout:
            fails.append(f"--server unavailable: exit {p.returncode}, "
                         f"{p.stdout!r}, {p.stderr!r}")
    return fails


def main() -> int:
    ap = argparse.ArgumentParser()
    ap.add_argument("--server", action="store_true")
    ap.add_argument("--mc-version", default="26.3")
    a = ap.parse_args()
    work = tempfile.mkdtemp(prefix="mcaml_repl_test_")
    lib = os.path.join(work, "lib.mcaml")
    lib2 = os.path.join(work, "lib2.mcaml")
    with open(lib, "w") as f:
        f.write(LIB)
    with open(lib2, "w") as f:
        f.write("let quad (x : int) : int = 4 * x\n")
    subst = {"lib": lib, "lib2": lib2, "mc": a.mc_version}
    server = (["--server", "--mc-version", a.mc_version] if a.server else ())
    sessions = (SERVER_SESSIONS if server else []) + SESSIONS
    shared = None
    fails = []
    try:
        for name, argv, stdin, expected in sessions:
            fails += run_session(name, argv, stdin, expected, subst, server)
            # The first session starts and stops its own server; the others
            # share one, so they also cover attaching to a running server.
            if server and shared is None:
                sys.path.insert(0, os.path.join(REPO, "verify", "server"))
                import mcserver
                shared = mcserver.Server(a.mc_version)
                if shared._pid() is not None:
                    print("note: a test server was already running")
                    shared = False
                else:
                    shared.start()
        if shared and shared._pid() is None:
            fails.append("a session stopped a server it had not started")
        if not server:
            fails += fake_server_tests(subst)
    finally:
        if shared:
            shared.stop()
        for p in (lib, lib2):
            os.unlink(p)
        os.rmdir(work)
    for f in fails:
        print("FAIL " + f)
    print(f"REPL {'PASSED' if not fails else 'FAILED'} "
          f"({len(sessions)} scripted sessions"
          + (f" on a Minecraft {a.mc_version} server)" if server else
             "; server backend checked without a server)"))
    return 0 if not fails else 1


if __name__ == "__main__":
    sys.exit(main())
