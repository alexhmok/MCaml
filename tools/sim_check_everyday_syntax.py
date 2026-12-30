#!/usr/bin/env python3
"""Check for scripts/tests/test_everyday_syntax.mcaml: `<>`, `mod`,
`not`, `@@`, patterns and annotations in `let`, `let .. and ..`, record
shorthand, list patterns, operators as functions, `let f = fun ..`,
top-level `let () =`, `assert`.

Every `let t_NAME () = .. (* N *)` in the source must return N. The
top-level statements run through __globals_init, over more than one tick.
A failed assertion must print its source position once, unset $ret, stop
every function of the run (also one that has paused), and leave nothing
behind: the next run gives the right answer.

    ./mcaml -o build_everyday < scripts/tests/test_everyday_syntax.mcaml
    python3 tools/sim_check_everyday_syntax.py build_everyday
"""
import copy
import os
import re
import subprocess
import sys
import tempfile

REPO = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
sys.path.insert(0, os.path.join(REPO, "sim"))
import layout  # noqa: E402
import sim  # noqa: E402

SOURCE = os.path.join(REPO, "scripts", "tests", "test_everyday_syntax.mcaml")

MAIN_LOG = 60 + sum(i % 3 for i in range(20000))


# (older spelling, new spelling): the new one must compile to the same
# files, so it costs nothing.
HEAD = """type p = { x : int; y : int }
let g a b = a * 10 + b
let u n = cmd! "say hi"
"""
SAME = [
    ("let f a b = if a != b then 1 else 2", "let f a b = if a <> b then 1 else 2"),
    ("let f a b = a % b", "let f a b = a mod b"),
    ("let f a = if a < 3 then 1 else 2", "let f a = if not (a < 3) then 2 else 1"),
    ("let f a b = a >= b", "let f a b = not (a < b)"),
    ("let f a = g 1 (g a 2)", "let f a = g 1 @@ g a @@ 2"),
    ("let f a = u a; 1", "let f a = let () = u a in 1"),
    ("let f a = let x = a + 1 in x * 2", "let f a = let x : int = (a + 1 : int) in x * 2"),
    ("let f a b = let x = a * b in let y = a + b in x - y",
     "let f a b = let x = a * b and y = a + b in x - y"),
    ("let f r = match r with { x = x; y = y } -> x + y", "let f r = let { x; y } = r in x + y"),
    ("let f r = match r with { x = x } -> x", "let f { x; _ } = x"),
    ("let f x y = { x = x; y = y }", "let f x y = { x; y; }"),
    ("let f a b = a + b", "let f a b = ( + ) a b"),
    ("let f a b = a % b * 2", "let f a b = ( mod ) a b * 2"),
    ("let f a b = a - b", "let f = fun a b -> a - b"),
    ("let f (a : int) (b : int) : int = a - b", "let f : int -> int -> int = fun a b -> a - b"),
    ("let f (a : int) (b : int) : int = a - b", "let f : int -> int -> int = fun a -> fun b -> a - b"),
    ("let rec f x = match x with 0 -> 0 | n -> f (n - 1)", "let rec f = function 0 -> 0 | n -> f (n - 1)"),
    ("let f l = match l with a :: b :: [] -> a + b | _ -> 0", "let f l = match l with [a; b] -> a + b | _ -> 0"),
    ("let f r x = { r with x = x }", "let f r x = { r with x }"),
]


def compiled(source):
    with tempfile.TemporaryDirectory() as d:
        r = subprocess.run([os.path.join(REPO, "mcaml"), "-o", d],
                           input=source + "\n", capture_output=True, text=True)
        if r.returncode:
            return r.stderr
        return {f: open(os.path.join(root, f), encoding="utf-8").read()
                for root, _, fs in os.walk(d) for f in fs}


def ticks(w, limit=20000):
    """Replay `schedule .. 1t` until nothing is due; the ticks it took."""
    n = 0
    while w.scheduled and n < limit:
        todo, w.scheduled = w.scheduled, []
        for name in todo:
            sim.run_function(w, name)
        n += 1
    return n


_loaded = []


def world():
    """A world just after the datapack was loaded."""
    if not _loaded:
        w = sim.World()
        sim.run_function(w, "__globals_init")
        ticks(w)
        _loaded.append((w.storage, w.scores))
    w = sim.World()
    storage, scores = copy.deepcopy(_loaded[0])
    w.storage.update(storage)
    w.scores.update(scores)
    return w


def call(w, name, *args):
    for i, a in enumerate(args):
        w.scores[f"param_{i}"] = a
    sim.run_function(w, name)
    return ticks(w)


def main() -> int:
    sim.DIR = os.path.abspath(sys.argv[1] if len(sys.argv) > 1 else "build_everyday")
    sys.setrecursionlimit(50000)
    with open(SOURCE, encoding="utf-8") as f:
        text = f.read()
    lines = text.split("\n")
    # The `(* N *)` that ends an entry, on its first line or a later one.
    wanted = []
    for m in re.finditer(r"^let (t_\w+) \(\)(.*?)\(\* (-?\d+) \*\)$", text, re.M | re.S):
        assert "\nlet " not in m.group(2), f"{m.group(1)} has no expected value"
        wanted.append((m.group(1), int(m.group(3))))
    assert [n for n, _ in wanted] == re.findall(r"^let (t_\w+)", text, re.M)
    bad = []

    def check(what, got, want):
        if got != want:
            bad.append(what)
            print(f"FAIL: {what}: {got} (want {want})")

    for name, want in wanted:
        w = world()
        call(w, name)
        check(name, "chain limit" if w.chain_aborts else w.scores.get("$ret"), want)

    files = layout.files(sim.DIR)
    # MCAML_YIELD_UNWIND=0: a failed assertion only leaves its function.
    stops = "__fail" in files

    w = sim.World()
    sim.run_function(w, "__globals_init")
    n = ticks(w)
    if stops:
        # (without the scheduler, a loop that pauses returns to its caller)
        check("top-level statements", w.storage["mcaml:heap"]["__g_log"][0], MAIN_LOG)
        check("top-level statements pause", n > 0, True)

    def line_of(needle):
        return next(i for i, l in enumerate(lines, 1) if needle in l)

    def failed(what, needle, name, *args, then=()):
        w = world()
        n = call(w, name, *args)
        check(f"{what}: messages", w.viz,
              ['tellraw @a {"text":"[MCaml] Assertion failed: '
               f'{FILE}:{line_of(needle)}","color":"red"}}'])
        if not stops:
            return
        check(f"{what}: $ret", w.scores.get("$ret"), None)
        check(f"{what}: $busy", w.scores.get("$busy"), 0)
        for path in ("U", "R"):
            check(f"{what}: records {path}", w.storage.get("mcaml:sched", {}).get(path), [])
        check(f"{what}: frames", w.storage.get("mcaml:stk", {}).get("frames"), [])
        name, args, want = then
        call(w, name, *args)
        check(f"{what}: next run", w.scores.get("$ret"), want)
        return n

    src = [l for f in files.values() for l in open(os.path.join(sim.DIR, f + ".mcfunction"),
                                              encoding="utf-8")
           if "Assertion failed" in l]
    FILE = re.search(r"failed: (.*?):\d+", src[0]).group(1)

    def passes(name, *args):
        w = world()
        call(w, name, *args)
        check(f"{name}{args}: no message", w.viz, [])
        return w.scores.get("$ret")

    check("a_direct(4)", passes("a_direct", 4), 41)
    check("a_false(2)", passes("a_false", 2), 20)
    check("a_unit(1)", passes("a_unit", 1), 2)
    check("a_deep(9)", passes("a_deep", 9), 9)
    check("a_closure(6)", passes("a_closure", 6), 84)
    check("a_closure(2)", passes("a_closure", 2), 102)
    check("a_heap(4)", passes("a_heap", 4), 5)
    if stops:
        check("a_loop(30000)", passes("a_loop", 30000),
              sum(i % 7 for i in range(30000)))

    failed("a_direct", "let checked", "a_direct", 0, then=("a_direct", (1,), 11))
    failed("a_false", "let a_false", "a_false", 3, then=("a_false", (1,), 10))
    failed("a_unit", "let a_unit", "a_unit", 0, then=("a_unit", (1,), 2))
    failed("a_closure", "let f = if n > 5", "a_closure", 7, then=("a_closure", (6,), 84))
    failed("a_heap", "let a_heap", "a_heap", 3, then=("a_heap", (4,), 5))
    # Fails after the loop has paused; nothing after the loop runs.
    n = failed("a_loop", "assert (i <> 40000)", "a_loop", 50000,
               then=("a_loop", (10,), sum(i % 7 for i in range(10))))
    if stops:
        check("a_loop pauses first", n > 2, True)
        w = world()
        call(w, "a_loop", 50000)
        check("a_loop: code after the failure", w.storage["mcaml:heap"]["__g_log"][2], 0)
        # Deep recursion, with frames on the stack and pauses on the way up.
        w = world()
        w.storage["mcaml:heap"]["__g_table"][0] = 1
        call(w, "a_deep", 3000)
        check("a_deep: messages", len(w.viz), 1)
        check("a_deep: $ret", w.scores.get("$ret"), None)
        w.storage["mcaml:heap"]["__g_table"][0] = 5
        call(w, "a_deep", 3000)
        check("a_deep: next run", w.scores.get("$ret"), 3000)
        # Until the clean-up on the next tick, nothing else starts.
        w = world()
        w.scores["param_0"] = 0
        sim.run_function(w, "a_direct")
        w.viz.clear()
        w.scores["param_0"] = 5
        sim.run_function(w, "a_direct")
        check("busy until the clean-up", "busy" in " ".join(w.viz), True)

    for old, new in SAME:
        check(f"same code: {new}", *(compiled(HEAD + s) for s in (new, old)))

    print(f"EVERYDAY SYNTAX {'FAILED' if bad else 'PASSED'} "
          f"({len(wanted)} functions, top-level statements, assertions)")
    return 1 if bad else 0


if __name__ == "__main__":
    sys.exit(main())
