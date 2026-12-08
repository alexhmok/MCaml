#!/usr/bin/env python3
"""Differential gate for sim/sim.py: the working-tree simulator must
behave exactly like a reference revision's.

    python3 tools/verify_sim.py [--base REV] [--quick]

The reference is `git show REV:sim/sim.py` (default HEAD), loaded as a
separate module. Two comparisons:

1. Every canary suite (tools/verify_canary.py SUITES) is compiled and its
   checker run in-process once per simulator (`import sim` resolves to
   the module under test). Stdout, exit status, and the full world state
   after every top-level run_function (scores, storage, say, viz,
   scheduled, chain count/aborts) must be identical.
2. Command corpus: generated one-file programs covering every command
   form the simulator models (each scoreboard operation over edge-case
   operands — negatives, zero divisors, int32 overflow — every condition
   form, each `execute store` variant passing and failing, storage
   set/append/remove/get, macro calls, return run), compared by final
   world state. Catches semantics the test programs exercise only in
   ways that don't survive to the end of a run.
3. Corpus sweep (skipped with --quick): every repo .mcaml is compiled
   (alone; programs that don't compile are skipped) and EVERY emitted
   function is run from a fresh world with param_0..3 = 3,2,1,0 under a
   20,000-command chain limit. Final world state, or the exception
   raised (type and message), must match.

Also prints the time each simulator took, so the gate doubles as the
benchmark for simulator performance work.
"""
import argparse
import contextlib
import copy
import glob
import importlib.util
import io
import os
import runpy
import shutil
import subprocess
import sys
import tempfile
import time

REPO = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
sys.path.insert(0, os.path.join(REPO, "tools"))
from verify_canary import SUITES  # noqa: E402

SWEEP_LIMIT = 20000
SWEEP_PARAMS = (3, 2, 1, 0)


def load_module(name, path):
    spec = importlib.util.spec_from_file_location(name, path)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


# Flat-name -> path index for either file layout (sim/layout.py), loaded
# by path like the sims so sim/ never goes on sys.path here.
layout = load_module("mcaml_layout", os.path.join(REPO, "sim", "layout.py"))


def snapshot(w):
    return copy.deepcopy({
        "scores": w.scores, "storage": w.storage, "say": w.say,
        "viz": w.viz, "scheduled": getattr(w, "scheduled", None),
        "chain_count": getattr(w, "chain_count", None),
        "chain_aborts": getattr(w, "chain_aborts", None),
    })


def run_checker(mod, checker, outdir):
    """Run [checker] against simulator module [mod]; return (stdout,
    exit code, [snapshot after each top-level run], seconds)."""
    log = []
    orig = mod.run_function

    def traced(world, name, depth=0, macros=None):
        orig(world, name, depth, macros)
        if depth == 0:
            log.append((name, snapshot(world)))

    mod.run_function = traced
    saved = sys.modules.get("sim")
    sys.modules["sim"] = mod
    buf = io.StringIO()
    code = 0
    t = time.time()
    try:
        with contextlib.redirect_stdout(buf), \
                contextlib.redirect_stderr(io.StringIO()):
            sys.argv = [checker, outdir]
            try:
                runpy.run_path(os.path.join(REPO, checker),
                               run_name="__main__")
            except SystemExit as e:
                code = e.code or 0
            except RecursionError:
                code = "crashed: RecursionError"
            except Exception as e:  # noqa: BLE001 — reported as a DIFF
                code = f"crashed: {type(e).__name__}: {e}"
    finally:
        dt = time.time() - t
        mod.run_function = orig
        if saved is not None:
            sys.modules["sim"] = saved
        else:
            sys.modules.pop("sim", None)
    return buf.getvalue(), code, log, dt


def sweep_one(mod, outdir, fname):
    mod.DIR = outdir
    w = mod.World(chain_limit=SWEEP_LIMIT)
    err = None
    try:
        with contextlib.redirect_stderr(io.StringIO()):
            if os.path.exists(os.path.join(outdir, "__globals_init.mcfunction")):
                mod.run_function(w, "__globals_init")
            for i, v in enumerate(SWEEP_PARAMS):
                w.scores[f"param_{i}"] = v
            mod.run_function(w, fname)
    except RecursionError:
        err = "RecursionError"
    except Exception as e:  # noqa: BLE001 — any exception must match
        err = f"{type(e).__name__}: {e}"
    return err, snapshot(w)


VALUES = (0, 1, -1, 7, -7, 3, -3, 2147483647, -2147483648)


def command_corpus():
    """[(name, [lines])]: single-file programs over scores $a/$b."""
    progs = []
    sets = [f"scoreboard players set $a vars {a}" for a in VALUES]
    for o in ("=", "+=", "-=", "*=", "/=", "%=", "<", ">", "><"):
        lines = []
        for a in VALUES:
            for b in VALUES:
                lines += [f"scoreboard players set $a vars {a}",
                          f"scoreboard players set $b vars {b}",
                          f"scoreboard players operation $a vars {o} $b vars",
                          f"execute store result storage mcaml:t r.v{len(lines)} "
                          f"int 1 run scoreboard players get $a vars"]
        progs.append((f"op_{len(progs)}", lines))
    for a in VALUES:
        lines = [f"scoreboard players set $a vars {a}",
                 "scoreboard players add $a vars 2147483647",
                 "scoreboard players remove $b vars 5"]
        conds = ["matches 0", "matches 1", "matches -1..", "matches ..-1",
                 "matches 1..5", "= $b vars", "< $b vars", "> $b vars",
                 "<= $b vars", ">= $b vars", "!= $b vars"]
        for i, c in enumerate(conds):
            for kw in ("if", "unless"):
                lines += [f"execute {kw} score $a vars {c} run say {kw}{i}",
                          f"execute store success score $s{i} vars {kw} "
                          f"score $a vars {c}",
                          f"execute store result score $q{i} vars {kw} "
                          f"score $a vars {c} run scoreboard players get $b vars",
                          f"execute store success score $p{i} vars {kw} "
                          f"score $a vars {c} run say s{i}"]
        progs.append((f"cond_{len(progs)}", sets + lines))
    progs.append(("storage", [
        "data modify storage mcaml:t a set value [1, 2, 3]",
        "data modify storage mcaml:t a append value 4",
        "data modify storage mcaml:t c set value {x: 1, y: [5, 6], z: {}}",
        "data modify storage mcaml:t c.y append value 7",
        "data remove storage mcaml:t a[0]",
        "data remove storage mcaml:t a[-1]",
        "execute store result score $g vars run data get storage mcaml:t a[1] 3",
        "execute store result score $h vars run data get storage mcaml:t c.y[-1] 1",
        "execute store result score $m vars run data get storage mcaml:t nope 1",
        "execute if data storage mcaml:t a[5] run say a5",
        "execute unless data storage mcaml:t a[5] run say no-a5",
        "execute if data storage mcaml:t c.x run say cx",
        "execute store result storage mcaml:t c.n int 2 run scoreboard players get $g vars",
        "data modify storage mcaml:tmp args set value {idx: 2, v: 9}",
        "function mcaml:macro with storage mcaml:tmp args",
        "function mcaml:macro with storage mcaml:t missing",
        "data remove storage mcaml:t c",
        "say done",
        "setblock 0 0 0 stone",
        "schedule function mcaml:storage 1t",
        "execute if score $g vars matches 6 run return run say early",
        "say unreachable",
    ]))
    progs.append(("macro", [
        "$scoreboard players set $mx vars $(idx)",
        "$data modify storage mcaml:t m$(idx) set value $(v)",
        "$say idx=$(idx)",
        "scoreboard players add $mc vars 1",
        "return 0",
        "say after-return",
    ]))
    return progs


def first_diff(a, b, path=""):
    if type(a) is not type(b):
        return f"{path}: {a!r} vs {b!r}"
    if isinstance(a, dict):
        for k in sorted(set(a) | set(b), key=str):
            if k not in a or k not in b:
                return f"{path}.{k}: {a.get(k, '<missing>')!r} vs " \
                       f"{b.get(k, '<missing>')!r}"
            d = first_diff(a[k], b[k], f"{path}.{k}")
            if d:
                return d
        return None
    if isinstance(a, list):
        if len(a) != len(b):
            return f"{path}: length {len(a)} vs {len(b)}"
        for i, (x, y) in enumerate(zip(a, b)):
            d = first_diff(x, y, f"{path}[{i}]")
            if d:
                return d
        return None
    return None if a == b else f"{path}: {a!r} vs {b!r}"


def main() -> int:
    ap = argparse.ArgumentParser()
    ap.add_argument("--base", default="HEAD")
    ap.add_argument("--quick", action="store_true")
    args = ap.parse_args()
    work = tempfile.mkdtemp(prefix="mcaml_simdiff_")
    bad = 0
    try:
        ref_src = subprocess.run(
            ["git", "-C", REPO, "show", f"{args.base}:sim/sim.py"],
            capture_output=True, check=True).stdout
        ref_path = os.path.join(work, "sim_ref.py")
        open(ref_path, "wb").write(ref_src)
        ref = load_module("sim_ref", ref_path)
        new = load_module("sim_new", os.path.join(REPO, "sim", "sim.py"))
        mcaml = os.path.join(REPO, "mcaml")

        t_ref = t_new = 0.0
        for sources, outdir, checker in SUITES:
            od = os.path.join(work, os.path.basename(outdir))
            src = b"".join(open(os.path.join(REPO, s), "rb").read()
                           for s in sources)
            r = subprocess.run([mcaml, "-o", od], input=src,
                               capture_output=True, cwd=REPO)
            if r.returncode != 0:
                print(f"COMPILE FAIL {outdir}")
                bad += 1
                continue
            a = run_checker(ref, checker, od)
            b = run_checker(new, checker, od)
            t_ref += a[3]
            t_new += b[3]
            tag = os.path.basename(checker)
            if a[0] != b[0] or a[1] != b[1]:
                print(f"DIFF {tag}: stdout/exit differ (exit {a[1]} vs {b[1]})")
                bad += 1
            elif len(a[2]) != len(b[2]):
                print(f"DIFF {tag}: {len(a[2])} vs {len(b[2])} top-level runs")
                bad += 1
            else:
                for (na, sa), (nb, sb) in zip(a[2], b[2]):
                    d = first_diff(sa, sb) if na == nb else f"run {na} vs {nb}"
                    if d:
                        print(f"DIFF {tag} after run of {na}: {d}")
                        bad += 1
                        break
            print(f"suite {tag:28} ref {a[3]:6.2f}s  new {b[3]:6.2f}s  "
                  f"({len(a[2])} runs)")
        print(f"suites total: ref {t_ref:.2f}s  new {t_new:.2f}s  "
              f"speedup {t_ref / max(t_new, 1e-9):.1f}x")

        cdir = os.path.join(work, "commands")
        os.makedirs(cdir)
        progs = command_corpus()
        for name, lines in progs:
            with open(os.path.join(cdir, f"{name}.mcfunction"), "w") as f:
                f.write("\n".join(lines) + "\n")
        for name, _ in progs:
            if name == "macro":
                continue
            a = sweep_one(ref, cdir, name)
            b = sweep_one(new, cdir, name)
            d = (f"exception {a[0]!r} vs {b[0]!r}" if a[0] != b[0]
                 else first_diff(a[1], b[1]))
            if d:
                bad += 1
                print(f"DIFF command corpus {name}: {d}")
        print(f"command corpus: {len(progs) - 1} programs")

        if not args.quick:
            srcs = sorted(glob.glob(f"{REPO}/scripts/**/*.mcaml", recursive=True)
                          + glob.glob(f"{REPO}/lib/*.mcaml")
                          + glob.glob(f"{REPO}/t/*.mcaml"))
            n = 0
            s_ref = s_new = 0.0
            for i, path in enumerate(srcs):
                od = os.path.join(work, f"sweep{i}")
                r = subprocess.run([mcaml, path, "-o", od], capture_output=True,
                                   cwd=os.path.dirname(path))
                if r.returncode != 0:
                    continue
                # Every file, nested folders included
                # (MCAML_NESTED_FILES=1); a flat build sweeps as before.
                for fname in layout.files(od).values():
                    n += 1
                    t = time.time()
                    a = sweep_one(ref, od, fname)
                    s_ref += time.time() - t
                    t = time.time()
                    b = sweep_one(new, od, fname)
                    s_new += time.time() - t
                    d = None
                    if a[0] != b[0]:
                        d = f"exception {a[0]!r} vs {b[0]!r}"
                    else:
                        d = first_diff(a[1], b[1])
                    if d:
                        bad += 1
                        print(f"DIFF {os.path.relpath(path, REPO)} "
                              f"{fname}: {d}")
                shutil.rmtree(od, ignore_errors=True)
            print(f"sweep: {n} function runs; ref {s_ref:.2f}s  new "
                  f"{s_new:.2f}s  speedup {s_ref / max(s_new, 1e-9):.1f}x")
    finally:
        shutil.rmtree(work, ignore_errors=True)
    print(f"{'PASS' if not bad else 'FAIL'} sim differential vs "
          f"{args.base}: {bad} mismatches")
    return 1 if bad else 0


if __name__ == "__main__":
    sys.exit(main())
