#!/usr/bin/env python3
"""Ground truth: run compiled .mcfunction files on a real (headless) vanilla
server and compare with sim.py and the Lean model.

  diff_server.py functions BUILD_DIR [--trials N] [--seed S] [--only FN ...]
      Three-way check (server / sim.py / Lean `mcverify eval`) on every
      function inside the Lean stage-1 subset: random + edge-value initial
      scores for every slot, compare every slot and the executed `say` lines.

  diff_server.py suite BUILD_DIR --entry FN [--init FN ...]
      Whole-program check on server vs sim.py (any commands, incl. storage,
      macros, recursion): run the init functions then the entry from a clean
      scoreboard + storage, compare every score and every `say` line.

  diff_server.py canary BUILD_ROOT
      Every entry point of every canary suite (built under BUILD_ROOT, e.g.
      by verify/work/canary_isolated.py), each from a clean state: full
      score + say comparison, server vs sim.py.

  diff_server.py [--mc VERSION] packed [BUILD_ROOT] [--env K=V ...] [--zip]
      Package every canary build with tools/pack_datapack.py, load it into
      the world, and check: no load errors; the #minecraft:load tag ran
      (objective, $c256, chain-length game rule under the version's name);
      every canary entry point matches sim.py, a paused or yielding run
      after it has resumed on real game ticks; cross-tick loops finish.
      --zip packs a .zip instead of a folder. --env compiles the suites
      with these variables into a temporary folder instead of taking
      BUILD_ROOT (e.g. MCAML_NESTED_FILES=1 MCAML_TICK_COMMANDS=2000
      forces pauses); $ret must then also equal a default build's, unless
      the build uses the legacy yields. The function paths that ran are
      summarized by shape.
      MCVERIFY_PACKER=<path> tests another packer script (e.g. an old one).

  diff_server.py ticks BUILD_DIR --start FN --until SLOT=VAL
                 [--init FN ...] [--set SLOT=VAL ...] [--expect SLOT=VAL ...]
      Run FN, then let the REAL tick scheduler run (20 TPS) until SLOT holds
      VAL: `schedule … 1t` continuations and tick_guard yields execute as in
      a world. Reports the exact tick count (game time). sim.py has no
      scheduler (its checkers re-enter the loop by hand), so this is the
      only end-to-end test of cross-tick behaviour.

  diff_server.py chain-cases [CASES_DIR]
      maxCommandChainLength calibration: every c_*.mcfunction in CASES_DIR
      (default verify/tests/chain_cost) declares `# cost: N`, the commands
      one top-level run of it uses. Checks the server hits the limit at N
      and not at N+1, and that sim.py counts exactly N.

  diff_server.py semantics [CASES_DIR] [--record] [--only CASE ...]
      Hand-written semantic cases (default verify/tests/sim_semantics, see
      tools/test_sim_semantics.py): run each case on the server with its
      `# entities:` counts of summoned markers and measure scores, say
      lines, entities left and the command quota used (bisected with the
      chain-length rule). Compares with the `# @N:` lines recorded in the
      file and with sim.py; --record rewrites those lines from the server.

  diff_server.py chain BUILD_DIR --entry FN [--init FN ...] [--set SLOT=VAL ...]
      The same check on a compiled program (tools/MANUAL_TEST.md step 8):
      sim.py's count N for FN (after the init functions) must be vanilla's:
      at limit N the run completes (every score and say line as an
      unlimited run) and uses the whole quota; at N+1 it does not hit the
      limit; at N-1 it is cut off.

The server is started on demand and left running (verify/server/mcserver.py
stop` shuts it down). Exit 1 on any mismatch.
"""
import argparse
import json
import os
import random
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

MCVERIFY = os.path.join(HERE, ".lake", "build", "bin", "mcverify")
EDGE = [0, 1, -1, 2, -2, 3, 7, 10, 100, 255, 256, 65536,
        2**31 - 1, -2**31, 2**31 - 2, -2**31 + 1]
# `say` lines in the server log: "[Not Secure] [Rcon] text" from the
# console, "[Not Secure] [Marker] text" from an `execute as` entity.
SAY_RE = re.compile(r"\[Not Secure\] \[[^\]]+\] (.*)$|\[Rcon\] (.*)$")


# Slots holding a game-time reading (MCAML_YIELD_UNWIND's budget clock):
# the server's real game time vs sim.py's one-tick-per-top-level-run
# model, so they differ by construction and are not compared.
CLOCK_SLOTS = {"$budget_now", "$budget_tick"}


# ---------------------------------------------------------------- helpers
def load_dir(d):
    """Function name (a path in an MCAML_NESTED_FILES=1 build) -> text."""
    out = {}
    for root, _, names in os.walk(d):
        for n in names:
            if n.endswith(".mcfunction"):
                p = os.path.join(root, n)
                name = os.path.relpath(p, d)[:-len(".mcfunction")]
                with open(p) as f:
                    out[name.replace(os.sep, "/")] = f.read()
    return out


def storage_roots(files):
    """(storage id, top-level key) pairs the files mention, e.g.
    ("mcaml:heap", "arr3"), so a reset can remove exactly those."""
    roots = set()
    for t in files.values():
        for sid, key in re.findall(r"storage (mcaml:[A-Za-z0-9_]+) ([A-Za-z_][A-Za-z0-9_]*)", t):
            roots.add((sid, key))
    return sorted(roots)


class Ground:
    """The server plus helpers to reset state and read results."""

    def __init__(self, version: str = mcserver.VERSION):
        self.s = mcserver.Server(version).start()
        # Keep the chunks around the origin loaded: tests summon entities
        # there, and once the world has ticked (packed/ticks modes) the
        # unforced chunks unload and summoned entities vanish from @e.
        self.s.cmd("forceload add -16 -16 15 15")
        self.log = os.path.join(self.s.dir, "stdout.log")
        self.installed = None

    def install(self, d):
        files = load_dir(d)
        if self.installed != os.path.abspath(d):
            off = os.path.getsize(self.log)
            self.s.install_functions(files)
            self.installed = os.path.abspath(d)
            with open(self.log) as f:
                f.seek(off)
                errs = [l.strip() for l in f if "Failed to load function" in l
                        or "Couldn't load" in l or "Unknown or incomplete" in l]
            if errs:
                print(f"LOAD ERRORS in {d}:\n  " + "\n  ".join(errs[:20]))
        return files

    def reset(self, files):
        """Clean slate matching sim.World() / the packer's init.mcfunction:
        no scores except the runtime constant $c256 = 256, empty storage."""
        self.s.cmd("scoreboard players reset * vars")
        self.s.cmd("scoreboard players set $c256 vars 256")
        for sid, key in storage_roots(files):
            self.s.cmd(f"data remove storage {sid} {key}")

    def run(self, fn):
        """Run a function (None: just sync with the log); return the `say`
        lines it produced."""
        tag = f"__mcv_{time.time_ns()}"
        off = os.path.getsize(self.log)
        self.s.cmd(f"say {tag}_begin")
        out = self.s.cmd(f"function mcaml:{fn}") if fn else ""
        self.s.cmd(f"say {tag}_end")
        for _ in range(200):
            with open(self.log) as f:
                f.seek(off)
                text = f.read()
            if f"{tag}_end" in text:
                break
            time.sleep(0.01)
        lines = chat_lines(text)
        # maxCommandChainLength: vanilla logs this when a run used up its
        # quota (also when the quota ran out exactly on the last command).
        body = text[text.index(f"{tag}_begin"):text.index(f"{tag}_end")]
        self.limit_hit = "Command execution stopped due to limit" in body
        b = lines.index(f"{tag}_begin")
        e = lines.index(f"{tag}_end")
        if "Unknown function" in out or "Unknown or incomplete" in out:
            raise RuntimeError(f"server could not run mcaml:{fn}: {out}")
        return lines[b + 1:e]

    def set_chain_limit(self, n):
        """Set maxCommandChainLength under this version's rule name."""
        new, old, _ = next(r for r in mcserver.GAMERULES
                           if r[1] == "maxCommandChainLength")
        out = self.s.cmd(f"gamerule {new} {n}")
        if "now set" not in out and "set to" not in out:
            self.s.cmd(f"gamerule {old} {n}")

    def run_limited(self, fn, n):
        """Run fn with maxCommandChainLength n; return (say lines, whether
        the run hit the limit). The rule is restored afterwards."""
        self.set_chain_limit(n)
        try:
            says = self.run(fn)
        finally:
            self.set_chain_limit(2147483647)
        return says, self.limit_hit

    def get(self, name):
        out = self.s.cmd(f"scoreboard players get {name} vars")
        m = re.search(r" has (-?\d+) \[", out)
        return int(m.group(1)) if m else None   # None = unset

    def all_scores(self):
        out = self.s.cmd("scoreboard players list")
        m = re.search(r"tracked entit[a-z/]*: (.*)$", out, re.S)
        if not m:
            return {}
        names = [n.strip() for n in m.group(1).split(", ") if n.strip()]
        return {n: v for n in names if (v := self.get(n)) is not None}


def sim_run(d, fns, init_scores):
    sim.DIR = d
    w = sim.World()
    w.scores.clear()
    w.scores.update(init_scores)
    for fn in fns:
        sim.run_function(w, fn)
    return w


# ---------------------------------------------------------------- modes
def mode_functions(a, g):
    d = os.path.abspath(a.build_dir)
    files = g.install(d)
    fns = sorted(a.only or files)
    rng = random.Random(a.seed)
    bad = checked = skipped = 0
    for fn in fns:
        r = subprocess.run([MCVERIFY, "slots", d, fn], capture_output=True, text=True)
        if r.returncode != 0:
            skipped += 1
            continue
        names = r.stdout.split()
        trials = []
        for i in range(a.trials):
            pick = (lambda: rng.choice(EDGE)) if i % 2 else (lambda: rng.randint(-2**31, 2**31 - 1))
            t = {n: pick() for n in names}
            if "$c256" in t:
                t["$c256"] = 256
            trials.append(t)
        inp = "".join(" ".join(f"{k}={v}" for k, v in t.items()) + "\n" for t in trials)
        lr = subprocess.run([MCVERIFY, "eval", d, fn], input=inp, capture_output=True, text=True)
        lean = []
        for line in lr.stdout.splitlines():
            sl, _, ef = line.partition("\t")
            vals = {k: int(v) for k, v in (kv.split("=", 1) for kv in sl.split(" ") if kv)}
            says = [x[4:] for x in (ef.split("\x1f") if ef else []) if x.startswith("say ")]
            lean.append((vals, says))
        for t, (lv, ls) in zip(trials, lean):
            g.reset(files)
            for k, v in t.items():
                g.s.cmd(f"scoreboard players set {k} vars {v}")
            gs = g.run(fn)
            gv = {k: g.get(k) for k in names}
            w = sim_run(d, [fn], t)
            sv = {k: w.scores.get(k) for k in names}
            ss = list(w.say)
            if not (gv == lv == sv and gs == ls == ss):
                bad += 1
                diff = {k: {"server": gv[k], "lean": lv.get(k), "sim": sv[k]}
                        for k in names if not (gv[k] == lv.get(k) == sv[k])}
                print(f"MISMATCH {fn}: inputs={t}\n  {diff}"
                      + (f"\n  say server={gs} lean={ls} sim={ss}" if not (gs == ls == ss) else ""))
                break
        checked += 1
    print(f"{checked} functions x {a.trials} trials (server/sim/Lean), "
          f"{skipped} outside the Lean subset, {bad} mismatching")
    return 1 if bad else 0


def mode_suite(a, g):
    d = os.path.abspath(a.build_dir)
    files = g.install(d)
    g.reset(files)
    t0 = time.time()
    gs = []
    for fn in a.init + [a.entry]:
        gs += g.run(fn)
    secs = time.time() - t0
    gv = g.all_scores()
    w = sim_run(d, a.init + [a.entry], {"$c256": 256})
    sv = dict(w.scores)
    keys = sorted(set(gv) | set(sv))
    diffs = {k: (gv.get(k), sv.get(k)) for k in keys if gv.get(k) != sv.get(k) and k not in CLOCK_SLOTS}
    say_ok = gs == list(w.say)
    print(f"{a.entry}: server ran in {secs:.2f}s; {len(gv)} scores, {len(gs)} say lines")
    for k in ("$pass", "$fail", "$ret"):
        if k in gv or k in sv:
            print(f"  {k}: server={gv.get(k)} sim={sv.get(k)}")
    if diffs:
        print(f"  SCORE MISMATCHES (server, sim): {dict(list(diffs.items())[:25])}")
    if not say_ok:
        print(f"  SAY MISMATCH:\n    server={gs[:20]}\n    sim={list(w.say)[:20]}")
    if not diffs and say_ok:
        print("  server and sim.py agree on every score and say line")
    return 1 if diffs or not say_ok else 0


# Entries their checkers drive across ticks with specific inputs: covered by
# `ticks` mode on the real scheduler, not by a single cold run.
TICK_DRIVEN = {"stress_loop", "async_sum"}


def canary_entries(checker_src: str) -> list[str]:
    """Entry functions a tools/sim_check_*.py checker runs: literal
    `run_function w "x"` calls plus `("x", <int>)` expectation tuples.
    A checker with a SOURCE program runs all its `let t_NAME ()`."""
    names = re.findall(r'run_function\(\s*\w+,\s*"([A-Za-z0-9_]+)"', checker_src)
    names += re.findall(r'\("([A-Za-z0-9_]+)",\s*(?:\(\),\s*)?-?[\d_]+[,)]',
                        checker_src)
    m = re.search(r'^SOURCE = os\.path\.join\(REPO, (.*)\)$', checker_src, re.M)
    if m:
        path = os.path.join(REPO, *re.findall(r'"([^"]+)"', m.group(1)))
        with open(path, encoding="utf-8") as f:
            names += re.findall(r"^let (t_\w+) \(\)", f.read(), re.M)
    out = []
    for n in names:
        if n != "__globals_init" and n not in out:
            out.append(n)
    return out


def mode_canary(a, g):
    """Every entry of every canary suite (tools/verify_canary.py), each from a
    clean state with `__globals_init` first when the build has one: full
    score + say comparison, server vs sim.py."""
    sys.path.insert(0, os.path.join(REPO, "tools"))
    import verify_canary as vc
    bad = total = 0
    for _srcs, outdir, checker in vc.SUITES:
        d = os.path.join(a.build_root, os.path.basename(outdir))
        if not os.path.isdir(d):
            print(f"skip {d} (not built)")
            continue
        files = g.install(d)
        entries = canary_entries(open(os.path.join(REPO, checker)).read())
        init = ["__globals_init"] if "__globals_init" in files else []
        for e in entries:
            if e not in files or e in TICK_DRIVEN:
                continue
            total += 1
            g.reset(files)
            gs = []
            for fn in init + [e]:
                gs += g.run(fn)
            gv = g.all_scores()
            try:
                w = sim_run(d, init + [e], {"$c256": 256})
            except Exception as ex:  # noqa: BLE001 — report, keep sweeping
                bad += 1
                print(f"SIM CRASH {os.path.basename(d)}:{e}: {type(ex).__name__}: {ex}"
                      f"  (server: $ret={gv.get('$ret')}, say={gs[:3]})")
                continue
            sv = dict(w.scores)
            diffs = {k: (gv.get(k), sv.get(k)) for k in sorted(set(gv) | set(sv))
                     if gv.get(k) != sv.get(k) and k not in CLOCK_SLOTS}
            if diffs or gs != list(w.say):
                bad += 1
                print(f"MISMATCH {os.path.basename(d)}:{e} (server, sim): "
                      f"{dict(list(diffs.items())[:10])}"
                      + ("" if gs == list(w.say) else f"\n   say server={gs[:6]} sim={list(w.say)[:6]}"))
    print(f"{total} canary entry points: server vs sim.py, {bad} mismatching")
    return 1 if bad else 0


PACKED = "mcaml_packed"


def packer_init_lines() -> list[str]:
    """The packer's init.mcfunction body (without the gamerule line), for
    starting sim.py from the same state the load tag gives the server."""
    sys.path.insert(0, os.path.join(REPO, "tools"))
    import pack_datapack
    return [l for l in pack_datapack.INIT_MCFUNCTION.splitlines() if l.strip()]


def sim_packed_world(d, entries, init_lines, files):
    """entries run one after the other, each on a later tick than the end
    of the one before; [settled] = the ticks before the last one started."""
    sim.DIR = d
    w = sim.World()
    for line in init_lines:
        sim._exec_line(w, line, 0)
    w.settled = 1
    for fn in entries:
        sim.run_function(w, fn)
        if fn != entries[-1]:
            w.settled += run_out(w, files) or 0
    return w


MAX_ROUNDS = 3000


def run_out(w, files, max_rounds=MAX_ROUNDS):
    """Run what a sim run left scheduled for the next tick (a pause's
    resume, legacy yields and split chunks), round by round. Returns the
    number of ticks, None if there are more than max_rounds. Longer delays are a cmd!'s animation: left alone."""
    soon = set(re.findall(r"schedule function mcaml:(\S+) 1t\b",
                          "\n".join(files.values())))
    ticks = 0
    while todo := [f for f in dict.fromkeys(w.scheduled) if f in soon]:
        ticks += 1
        if ticks > max_rounds:
            return None
        w.scheduled.clear()
        for f in todo:
            sim.run_function(w, f)
    return ticks


def step_ticks(g, n):
    """Let exactly n game ticks run (as fast as the server can)."""
    if n:
        end = gametime(g) + n
        g.s.cmd("tick rate 1000")
        g.s.cmd(f"tick step {n}")
        t0 = time.time()
        while gametime(g) < end:
            if time.time() - t0 > 180:
                raise RuntimeError("the server stopped ticking")
            time.sleep(0.005)
        g.s.cmd("tick rate 20")


def chat_lines(text):
    return [m.group(1) if m.group(1) is not None else m.group(2)
            for l in text.splitlines() if (m := SAY_RE.search(l))]


def compile_suites(root, env):
    """Compile every canary suite under [root] with extra variables."""
    import verify_canary as vc
    for srcs, outdir, _ in vc.SUITES:
        text = "\n".join(open(os.path.join(REPO, p)).read() for p in srcs)
        r = subprocess.run([os.path.join(REPO, "mcaml"), "-o",
                            os.path.join(root, os.path.basename(outdir))],
                           input=text, capture_output=True, text=True,
                           cwd=REPO, env={**os.environ, **env})
        if r.returncode:
            sys.exit(f"{srcs[-1]} does not compile with {env}: {r.stderr}")


def shape(name):
    """`main/for3/arm2` -> `F/for#/arm#`: the kind of path, to show
    which kinds a run covered."""
    head, *rest = name.split("/")
    if head == "rt":
        return "rt/" + re.sub(r"\d+", "#", re.sub(r"^__g_\w+_", "__g_*_", rest[0]))
    kinds = []
    for c in rest:
        m = re.match(r"(for|lam)\d+(__)?", c)
        kinds.append((m.group(1) + "#" + ("__aids" if m.group(2) else "")) if m
                     else re.sub(r"\d+$", "#", c)
                     if re.fullmatch(r"(call|arm|cont|body|yield|[skweub])\d*", c)
                     else "aids")
    return "/".join(["F"] + kinds)


def log_since(g, off):
    with open(g.log) as f:
        f.seek(off)
        return f.read()


def run_until(g, start, slot, want, max_ticks=2000, max_seconds=180):
    """Run `start`, then let the real scheduler tick until slot == want.
    Returns ticks taken, or None on timeout."""
    t0, g0 = time.time(), gametime(g)
    g.run(start)
    g.s.cmd("tick unfreeze")
    try:
        while g.get(slot) != want:
            if gametime(g) - g0 > max_ticks or time.time() - t0 > max_seconds:
                return None
            time.sleep(0.01)
    finally:
        g.s.cmd("tick freeze")
    return gametime(g) - g0


# (build, start, inputs, done slot, expected scores) for the cross-tick
# loops the canary checkers drive by hand (tools/sim_check_{stress,suite}.py).
TICK_CASES = [
    ("build_s1", "stress_loop",
     {"param_0": 1, "param_1": 5000, **{f"param_{i}": 0 for i in range(2, 7)}},
     "$stress_done", {"$ret": 16392449}),
    ("build_suite", "async_start", {}, "$async_done",
     {"$ret": 1800030000, "$async_exit_runs": 1}),
]


def mode_packed(a, g):
    """Package every canary build with tools/pack_datapack.py, exactly as a
    user would, load it into the world, and check: no load errors; the
    #minecraft:load tag ran (objective, $c256, chain-length game rule under
    this version's name); every canary entry point matches sim.py started
    from the same init, run to its end across real ticks; the cross-tick
    loops finish on the real scheduler."""
    import tempfile
    sys.path.insert(0, os.path.join(REPO, "tools"))
    if not a.env:
        if not a.build_root:
            sys.exit("packed: give a BUILD_ROOT or --env")
        return packed_run(a, g, a.build_root, None)
    env = dict(kv.split("=", 1) for kv in a.env)
    with tempfile.TemporaryDirectory(prefix="mcaml_packed_") as td:
        root, ref = os.path.join(td, "build"), os.path.join(td, "default")
        compile_suites(root, env)
        # A legacy yield leaves its caller's $ret meaningless.
        if env.get("MCAML_YIELD_UNWIND") == "0":
            ref = None
        else:
            compile_suites(ref, {})
        return packed_run(a, g, root, ref)


GRAPH_ALGOS = ["bfs", "dfs", "dijkstra", "prim", "kruskal", "ek"]


def graph_animation(g, files, d, algo, init_lines):
    """One graph-viz animation from start to finish on the server's
    scheduler (each step schedules the next 20-40 ticks later) vs sim.py:
    scores and every result array. Returns (what ran, differences)."""
    start = f"{algo}_start"
    w = sim_packed_world(d, ["__globals_init", "graph_spawn", start], init_lines,
                         files)
    while run_out(w, files) is not None and w.scheduled:
        todo, w.scheduled[:] = list(dict.fromkeys(w.scheduled)), []
        for f in todo:
            sim.run_function(w, f)
    g.run("graph_spawn")
    step_ticks(g, w.settled)
    g0 = gametime(g)
    g.run(start)
    while g.get("$graph_done") != 1:
        if gametime(g) - g0 > 20000:
            return None, {"$graph_done": (g.get("$graph_done"), 1)}
        step_ticks(g, 40)
    ticks = gametime(g) - g0
    step_ticks(g, 100)
    gv, sv = g.all_scores(), dict(w.scores)
    diffs = {k: (gv.get(k), sv.get(k)) for k in sorted(set(gv) | set(sv))
             if gv.get(k) != sv.get(k) and k not in CLOCK_SLOTS}
    arrays = 0
    for aid, want in w.storage.get("mcaml:heap", {}).items():
        if isinstance(want, list) and all(isinstance(x, int) for x in want):
            out = g.s.cmd(f"data get storage mcaml:heap {aid}")
            got = [int(x) for x in re.findall(r"-?\d+", out.partition(": ")[2])]
            if len(want) > 100:     # vanilla abbreviates long lists
                continue
            arrays += 1
            if got != want:
                diffs[aid] = (got, want)
    return f"{ticks} ticks, {len(gv)} scores and {arrays} arrays", diffs


def packed_run(a, g, build_root, ref_root):
    import verify_canary as vc
    import zipfile
    init_lines = packer_init_lines()
    world_packs = os.path.join(g.s.dir, "world", "datapacks")
    dest = os.path.join(world_packs, PACKED + (".zip" if a.zip else ""))
    packed_id = os.path.basename(dest)
    g.s.cmd(f'datapack disable "file/{mcserver.PACK}"')
    bad = total = paused = 0
    ran = set()         # paths of nested helpers that ran
    real_run = sim.run_function

    def recording(w, name, *rest, **kw):
        ran.add(name)
        return real_run(w, name, *rest, **kw)
    fmt = mcserver.data_pack_format(g.s.version)
    print(f"== Minecraft {g.s.version} (data format {fmt})")
    try:
        for _srcs, outdir, checker in vc.SUITES:
            d = os.path.join(build_root, os.path.basename(outdir))
            if not os.path.isdir(d):
                continue
            name = os.path.basename(d)
            packer = os.environ.get("MCVERIFY_PACKER",
                                    os.path.join(REPO, "tools", "pack_datapack.py"))
            r = subprocess.run([sys.executable, packer,
                                "--input", d, "--name", PACKED,
                                "--output", dest + ("" if a.zip else "/")],
                               capture_output=True, text=True)
            if r.returncode != 0:
                print(f"PACK FAIL {name}: {r.stderr.strip()}")
                bad += 1
                continue
            if a.zip:
                with zipfile.ZipFile(dest) as z:
                    dirs = [n for n in z.namelist() if n.endswith("/")]
                if dirs:
                    print(f"  note: {name}'s zip has directory entries: {dirs[:3]}")
            files = load_dir(d)
            sched = sorted(set(re.findall(r"schedule function (\S+)",
                                          "\n".join(files.values()))))
            # Clean slate, then /reload: the load tag must do all the setup.
            g.s.cmd("scoreboard players reset * vars")
            g.s.cmd("scoreboard objectives remove vars")
            for sid, key in storage_roots(files):
                g.s.cmd(f"data remove storage {sid} {key}")
            off = os.path.getsize(g.log)
            g.s.cmd("reload")
            # The load tag runs on the next game TICK after a reload
            # (ServerFunctionManager.tick); let the world tick until it has.
            g.s.cmd("tick unfreeze")
            t0 = time.time()
            while g.get("$c256") != 256 and time.time() - t0 < 10:
                time.sleep(0.05)
            g.s.cmd("tick freeze")
            text = log_since(g, off)
            errs = [l.strip()[:200] for l in text.splitlines()
                    if "ERROR" in l or "Failed to" in l or "Couldn't" in l
                    or "missing following references" in l]
            enabled = g.s.cmd("datapack list enabled")
            rule = g.s.gamerule("max_command_sequence_length", "maxCommandChainLength")
            m = re.search(r"(-?\d+)\s*$", rule.strip())
            checks = {
                "pack enabled": f"file/{packed_id}" in enabled,
                "no load errors": not errs,
                "objective vars": "[vars]" in g.s.cmd("scoreboard objectives list"),
                "$c256 = 256": g.get("$c256") == 256,
                "chain length = 10000000": bool(m) and int(m.group(1)) == 10_000_000,
            }
            failed = [k for k, ok in checks.items() if not ok]
            if failed:
                bad += 1
                print(f"LOAD FAIL {name}: {failed}" + (f"\n   {errs[:5]}" if errs else ""))
                continue
            g.installed = None
            init = ["__globals_init"] if "__globals_init" in files else []
            entries = [e for e in canary_entries(open(os.path.join(REPO, checker)).read())
                       if e in files and e not in TICK_DRIVEN]
            for e in entries:
                total += 1
                g.s.cmd("scoreboard players reset * vars")
                for sid, key in storage_roots(files):
                    g.s.cmd(f"data remove storage {sid} {key}")
                g.s.cmd("function #minecraft:load")
                sim.run_function = recording
                try:
                    w = sim_packed_world(d, init + [e], init_lines, files)
                    ticks = run_out(w, files)
                except RecursionError:
                    ticks = None
                finally:
                    sim.run_function = real_run
                if ticks is None:
                    total -= 1
                    print(f"  not compared: {name}:{e} (over {MAX_ROUNDS} ticks "
                          "in the sim)")
                    continue
                # The load tag's __globals_init spends from its tick's
                # budget and can pause: start e on a later tick, as sim does.
                step_ticks(g, w.settled)
                off = os.path.getsize(g.log)
                g.run(e)
                step_ticks(g, ticks)
                g.run(None)         # flushes the log
                gs = [l for l in chat_lines(log_since(g, off))
                      if not l.startswith("__mcv_")]
                gv = g.all_scores()
                for t in sched:     # an animation's next step
                    g.s.cmd(f"schedule clear {t}")
                paused += ticks > 0
                if ref_root:
                    rd = os.path.join(ref_root, name)
                    rfiles = load_dir(rd)
                    rw = sim_packed_world(rd, init + [e], init_lines, rfiles)
                    run_out(rw, rfiles)
                    if gv.get("$ret") != rw.scores.get("$ret"):
                        bad += 1
                        print(f"RESULT {name}:{e}: $ret={gv.get('$ret')}, a "
                              f"default build gives {rw.scores.get('$ret')}")
                sv = dict(w.scores)
                diffs = {k: (gv.get(k), sv.get(k)) for k in sorted(set(gv) | set(sv))
                         if gv.get(k) != sv.get(k) and k not in CLOCK_SLOTS}
                if diffs or gs != list(w.say):
                    bad += 1
                    print(f"MISMATCH {name}:{e} (server, sim): {dict(list(diffs.items())[:8])}"
                          + ("" if gs == list(w.say) else
                             f"\n   say server={gs[:5]} sim={list(w.say)[:5]}"))
            for build, start, inputs, done, expect in TICK_CASES:
                if build != name or a.env:      # their ticks: default budget
                    continue
                total += 1
                g.s.cmd("scoreboard players reset * vars")
                for sid, key in storage_roots(files):
                    g.s.cmd(f"data remove storage {sid} {key}")
                g.s.cmd("function #minecraft:load")
                for k, v in inputs.items():
                    g.s.cmd(f"scoreboard players set {k} vars {v}")
                ticks = run_until(g, start, done, 1)
                got = {k: g.get(k) for k in expect}
                if ticks is None or got != expect:
                    bad += 1
                    print(f"TICKS FAIL {name}:{start}: ticks={ticks} got={got} want={expect}")
                else:
                    print(f"  ticks {name}:{start}: done after {ticks} real ticks, {got}")
            for algo in GRAPH_ALGOS if name == "build_graph" and not a.env else []:
                total += 1
                g.s.cmd("scoreboard players reset * vars")
                for sid, key in storage_roots(files):
                    g.s.cmd(f"data remove storage {sid} {key}")
                g.s.cmd("function #minecraft:load")
                sim.run_function = recording
                try:
                    what, diffs = graph_animation(g, files, d, algo, init_lines)
                finally:
                    sim.run_function = real_run
                bad += bool(diffs)
                print(f"  animation {algo}: " + (f"MISMATCH {diffs}" if diffs else
                      f"finished after {what} match sim.py"))
            print(f"  {name}: pack loads cleanly, load tag ran, "
                  f"{len(entries)} entry point(s) checked")
    finally:
        import shutil
        if os.path.isdir(dest):
            shutil.rmtree(dest)
        elif os.path.exists(dest):
            os.unlink(dest)
        g.s.cmd("reload")
        g.s.cmd(f'datapack enable "file/{mcserver.PACK}"')
        g.installed = None
    kinds = {}
    for n in ran:
        if "/" in n:
            kinds.setdefault(shape(n), n)
    if kinds:
        print("  nested paths that ran, by shape (example):")
        for k, n in sorted(kinds.items()):
            print(f"    {k:24} mcaml:{n}")
    print(f"{g.s.version}: {total} packed entry points + tick loops"
          f"{' (zip)' if a.zip else ''}, {paused} of them paused/yielded, "
          f"{bad} failures")
    return 1 if bad else 0


# --------------------------------------------------- maxCommandChainLength
def mode_chain_cases(a, g):
    d = os.path.abspath(a.cases_dir)
    files = g.install(d)
    bad = 0
    for fn in sorted(f for f in files if f.startswith("c_")):
        want = int(re.search(r"^# cost: (\d+)", files[fn], re.M).group(1))
        w = sim_run(d, [fn], {"$c256": 256})
        w2 = sim.World(chain_limit=None)
        sim.run_function(w2, fn)
        hits = {}
        for n in (want, want + 1):
            g.reset(files)
            hits[n] = g.run_limited(fn, n)[1]
        ok = hits[want] and not hits[want + 1] and w2.chain_count == want
        bad += not ok
        print(f"  {'ok ' if ok else 'BAD'} {fn}: cost {want}; server hit limit "
              f"at {want}: {hits[want]}, at {want + 1}: {hits[want + 1]}; "
              f"sim counts {w2.chain_count}")
    print(f"chain-cases: {sum(f.startswith('c_') for f in files)} cases, {bad} mismatches")
    return 1 if bad else 0


def mode_chain(a, g):
    d = os.path.abspath(a.build_dir)
    files = g.install(d)
    sets = [kv.split("=") for kv in a.set]

    def prepare():
        g.reset(files)
        for fn in a.init:
            g.run(fn)
        for k, v in sets:
            g.s.cmd(f"scoreboard players set {k} vars {v}")

    # sim's count N (unlimited) and its final state.
    sim.DIR = d
    w = sim.World(chain_limit=None)
    for fn in a.init:
        sim.run_function(w, fn)
    for k, v in sets:
        w.scores[k] = int(v)
    sim.run_function(w, a.entry)
    n = w.chain_count
    prepare()
    full_say = g.run(a.entry)
    full = g.all_scores()
    rc = 0
    for lim, want_hit, want_full in ((n, True, True), (n + 1, False, True),
                                      (n - 1, True, False)):
        prepare()
        says, hit = g.run_limited(a.entry, lim)
        same = g.all_scores() == full and says == full_say
        ok = hit == want_hit and (same == want_full or not want_full and same)
        if not want_full and same:
            note = " (the dropped command had no visible effect)"
        else:
            note = ""
        rc |= not ok
        print(f"  limit {lim}: server hit limit={hit} (want {want_hit}), "
              f"result {'complete' if same else 'cut off'}{note}"
              f"{'' if ok else '  MISMATCH'}")
    print(f"{a.entry}: sim.py counts {n}; "
          + ("server agrees" if rc == 0 else "server DISAGREES"))
    return rc


def chat_copies(files):
    """zc/<name> -> [files] with each `tellraw @a X` line replaced by one
    that puts X in a boss bar's name if it is the $__want-th run so far."""
    out = {}
    for name, text in files.items():
        text = re.sub(r"function mcaml:", "function mcaml:zc/", text)
        out["zc/" + name] = re.sub(
            r"^(\$?)tellraw @a ",
            r"scoreboard players add $__k vars 1\n"
            r"\1execute if score $__k vars = $__want vars run "
            r"bossbar set mcaml:chat name ", text, flags=re.M)
    return out


def mode_semantics(a, g):
    sys.path.insert(0, os.path.join(REPO, "tools"))
    import test_sim_semantics as tss
    d = os.path.abspath(a.cases_dir)
    files = load_dir(d)
    tmp = tempfile.mkdtemp(prefix="mcv_sem_")
    try:
        for name, text in {**files, **chat_copies(files)}.items():
            path = os.path.join(tmp, name + ".mcfunction")
            os.makedirs(os.path.dirname(path), exist_ok=True)
            with open(path, "w", encoding="utf-8") as f:
                f.write(text)
        g.install(tmp)
    finally:
        shutil.rmtree(tmp, ignore_errors=True)
    g.s.cmd('bossbar add mcaml:chat ""')
    bad = runs = 0

    def prep(n):
        g.reset(files)
        g.s.cmd("kill @e[type=!player]")
        for i in range(n):
            g.s.cmd(tss.summon_line(i))

    def chat(fn, n):
        """The text of each `tellraw` line the case runs. Nobody is online
        to receive it, so a copy of the files under zc/ puts the k-th one
        in a boss bar's name (same argument type, resolved the same way),
        which `bossbar list` shows; one run per message."""
        out = []
        while True:
            prep(n)
            g.s.cmd('bossbar set mcaml:chat name ""')
            g.s.cmd("scoreboard players set $__k vars 0")
            g.s.cmd(f"scoreboard players set $__want vars {len(out) + 1}")
            g.run("zc/" + fn)
            if g.get("$__k") <= len(out):
                return out
            shown = g.s.cmd("bossbar list")
            out.append(re.search(r"active: \[(.*)\]$", shown, re.S).group(1))

    def measure(fn, n):
        prep(n)
        says = g.run(fn)
        scores = {k: v for k, v in g.all_scores().items() if k != "$c256"}
        ents = int(re.search(r"(\d+)", g.s.cmd(
            "execute store result score $__n vars if entity @e[type=!player]")
            .replace("Test failed", "0")).group(1))
        lo, hi = 1, 1 << 12
        while lo < hi:      # the smallest limit the run does not hit
            mid = (lo + hi) // 2
            prep(n)
            if g.run_limited(fn, mid)[1]:
                lo = mid + 1
            else:
                hi = mid
        got = {"cost": lo - 1, "ents": ents, "scores": scores, "say": says}
        if fn.startswith("t_c_"):
            got["chat"] = chat(fn, n)
        return got

    for c in tss.load_cases(d):
        if a.only and c["name"] not in a.only:
            continue
        recs = {}
        for n in c["ns"]:
            runs += 1
            got = measure(c["name"], n)
            recs[n] = got
            want = c["rec"].get(n)
            try:
                simr = tss.sim_case(sim, d, c["name"], n)
            except Exception as e:  # noqa: BLE001 -- reported below
                simr = f"crash {type(e).__name__}: {e}"
            if not a.record and want != got:
                bad += 1
                print(f"SERVER != RECORDED {c['name']}@{n}: server={got} "
                      f"recorded={want}")
            if simr != got:
                bad += 1
                print(f"SIM != SERVER {c['name']}@{n}: server={got} sim={simr}")
        if a.record:
            text = open(c["path"]).read()
            keep = [l for l in text.splitlines() if not tss.REC_RE.match(l)]
            at = next((i + 1 for i, l in enumerate(keep)
                       if l.startswith("# entities:")), 0)
            new = [f"# @{n}: cost={r['cost']} ents={r['ents']} "
                   f"scores={json.dumps(r['scores'], sort_keys=True)} "
                   f"say={json.dumps(r['say'])}"
                   + (f" chat={json.dumps(r['chat'])}" if "chat" in r else "")
                   for n, r in recs.items()]
            with open(c["path"], "w") as f:
                f.write("\n".join(keep[:at] + new + keep[at:]) + "\n")
    g.s.cmd("bossbar remove mcaml:chat")
    g.s.cmd("kill @e[type=!player]")
    print(f"semantics: {runs} case runs on the server, {bad} mismatches"
          + (" (recorded)" if a.record else ""))
    return 1 if bad else 0


def gametime(g) -> int:
    return int(re.search(r"(-?\d+)", g.s.cmd("time query gametime")).group(1))


def mode_ticks(a, g):
    """Run an entry, then let the REAL tick scheduler run (unfrozen, 20 TPS)
    until SLOT=VAL; scheduled continuations (`schedule … 1t`) and tick_guard
    yields execute exactly as in a world."""
    d = os.path.abspath(a.build_dir)
    files = g.install(d)
    g.reset(files)
    slot, want = a.until.split("=")
    for fn in a.init:
        g.run(fn)
    for kv in a.set:
        k, v = kv.split("=")
        g.s.cmd(f"scoreboard players set {k} vars {v}")
    t0, g0 = time.time(), gametime(g)
    g.run(a.start)
    g.s.cmd("tick unfreeze")
    try:
        while g.get(slot) != int(want):
            if gametime(g) - g0 > a.max_ticks or time.time() - t0 > a.max_seconds:
                print(f"FAIL: {slot}={g.get(slot)} after {gametime(g) - g0} ticks, "
                      f"{time.time() - t0:.0f}s wall (is the server ticking?)")
                return 1
            time.sleep(0.01)
    finally:
        g.s.cmd("tick freeze")
    ticks = gametime(g) - g0
    print(f"{a.start}: {slot}={want} after {ticks} real ticks "
          f"({time.time() - t0:.2f}s wall)")
    rc = 0
    for kv in a.expect:
        k, v = kv.split("=")
        got = g.get(k)
        ok = got == int(v)
        rc |= not ok
        print(f"  {k} = {got} {'OK' if ok else f'FAIL (want {v})'}")
    return rc


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--mc", default=mcserver.VERSION,
                    help="Minecraft server version (default %(default)s)")
    sub = ap.add_subparsers(dest="mode", required=True)
    f = sub.add_parser("functions")
    f.add_argument("build_dir")
    f.add_argument("--trials", type=int, default=10)
    f.add_argument("--seed", type=int, default=1)
    f.add_argument("--only", nargs="*")
    s = sub.add_parser("suite")
    s.add_argument("build_dir")
    s.add_argument("--entry", required=True)
    s.add_argument("--init", nargs="*", default=[])
    c = sub.add_parser("canary")
    c.add_argument("build_root", help="dir holding the canary build_* dirs")
    pk = sub.add_parser("packed")
    pk.add_argument("build_root", nargs="?",
                    help="dir holding the canary build_* dirs")
    pk.add_argument("--env", nargs="*", default=[], metavar="K=V",
                    help="compile the suites with these variables instead")
    pk.add_argument("--zip", action="store_true", help="pack as a .zip")
    t = sub.add_parser("ticks")
    t.add_argument("build_dir")
    t.add_argument("--start", required=True)
    t.add_argument("--until", required=True)
    t.add_argument("--init", nargs="*", default=[])
    t.add_argument("--set", nargs="*", default=[], help="SLOT=VAL before start")
    t.add_argument("--expect", nargs="*", default=[], help="SLOT=VAL after")
    t.add_argument("--max-ticks", type=int, default=2000)
    t.add_argument("--max-seconds", type=float, default=180)
    cc = sub.add_parser("chain-cases")
    cc.add_argument("cases_dir", nargs="?",
                    default=os.path.join(HERE, "tests", "chain_cost"))
    se = sub.add_parser("semantics")
    se.add_argument("cases_dir", nargs="?",
                    default=os.path.join(HERE, "tests", "sim_semantics"))
    se.add_argument("--record", action="store_true")
    se.add_argument("--only", nargs="*")
    ch = sub.add_parser("chain")
    ch.add_argument("build_dir")
    ch.add_argument("--entry", required=True)
    ch.add_argument("--init", nargs="*", default=[])
    ch.add_argument("--set", nargs="*", default=[], help="SLOT=VAL before entry")
    a = ap.parse_args()
    g = Ground(a.mc)
    return {"functions": mode_functions, "suite": mode_suite, "canary": mode_canary,
            "packed": mode_packed, "ticks": mode_ticks,
            "chain-cases": mode_chain_cases, "chain": mode_chain,
            "semantics": mode_semantics}[a.mode](a, g)


if __name__ == "__main__":
    sys.exit(main())
