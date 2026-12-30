#!/usr/bin/env python3
"""Differential fuzzer for MCaml (PRODUCTION_PLAN 5a).

Generates random well-typed programs (gen.py), compiles each under a set of
build configurations (default, MCAML_O0=1, every MCAML_NO_* pass toggle,
MCAML_OUTLINE_ARMS=1, MCAML_NESTED_FILES=1, MCAML_DEBUG_INFO=1, ...), runs
every entry point in sim/sim.py on a few inputs, and compares $ret, `say`
output and final global-array contents against a Python reference
evaluator (oracle.py) — so a bug shared by every build is caught too.
Also checks the byte-level invariants: a MCAML_DEBUG_INFO=1 build with
`#` lines dropped, and a MCAML_NO_LOCS=1 build, equal the default build.

Failures are shrunk (shrink.py) to a minimal program and written to the
output directory as <kind>-<seed>.mcaml plus a .txt report.

    python3 tools/fuzz/fuzz.py --seed 1 --count 200
    python3 tools/fuzz/fuzz.py --seed 1 --time 600 --jobs 6 --out /tmp/fz

Exit status 0 iff no finding. Generation is seed-deterministic: program i
of a run is generate(seed + i).
"""
import argparse
import os
import random
import re
import shutil
import subprocess
import sys
import tempfile
import time

HERE = os.path.dirname(os.path.abspath(__file__))
REPO = os.path.dirname(os.path.dirname(HERE))
sys.path.insert(0, HERE)
sys.path.insert(0, os.path.join(REPO, "sim"))

import gen       # noqa: E402
import mcast     # noqa: E402
import oracle    # noqa: E402
import sim       # noqa: E402

MCAML = os.environ.get("MCAML_BIN", os.path.join(REPO, "_build", "default", "src", "main.exe"))

# name -> extra environment. "default" is the reference build.
CONFIGS = {
    "default": {},
    "O0": {"MCAML_O0": "1"},
    "no_inline": {"MCAML_NO_INLINE": "1"},
    "no_m3a": {"MCAML_NO_M3A": "1"},
    "no_licm": {"MCAML_NO_LICM": "1"},
    "no_sr": {"MCAML_NO_SR": "1"},
    "no_unroll": {"MCAML_NO_UNROLL": "1"},
    "no_sroa": {"MCAML_NO_SROA": "1"},
    "no_deadval": {"MCAML_NO_DEADVAL": "1"},
    "no_mutual_tail": {"MCAML_NO_MUTUAL_TAIL": "1"},
    "no_call_windows": {"MCAML_NO_CALL_WINDOWS": "1"},
    "no_cell_share": {"MCAML_NO_CELL_SHARE": "1"},
    "no_guard_remat": {"MCAML_NO_GUARD_REMAT": "1"},
    "no_licm_scalar": {"MCAML_NO_LICM_SCALAR": "1"},
    "no_inline2": {"MCAML_NO_INLINE2": "1"},
    "no_ref_fold": {"MCAML_NO_REF_FOLD": "1"},
    "outline": {"MCAML_OUTLINE_ARMS": "1"},
    "outline_O0": {"MCAML_OUTLINE_ARMS": "1", "MCAML_O0": "1"},
    "nested": {"MCAML_NESTED_FILES": "1"},
    "debug": {"MCAML_DEBUG_INFO": "1"},
    # Every ref and array literal on the heap: the compiler's choice of a
    # fixed place must never show.
    "no_fixed_refs": {"MCAML_NO_FIXED_REFS": "1"},
    "no_fixed_refs_O0": {"MCAML_NO_FIXED_REFS": "1", "MCAML_O0": "1"},
    "no_fixed_refs_tiny": {"MCAML_NO_FIXED_REFS": "1",
                           "MCAML_TICK_COMMANDS": "60",
                           "MCAML_TICK_BUDGET": "6"},
    # The scheduler: results arrive after the scheduled resumes;
    # the tiny budget makes nearly every loop pause, at every depth.
    "unwind_tiny": {"MCAML_TICK_COMMANDS": "60"},
    # ... and tick_split cuts every few commands: cut checkpoints pause
    # mid-function, at every call depth.
    "unwind_cuts": {"MCAML_TICK_COMMANDS": "60",
                    "MCAML_TICK_BUDGET": "6"},
    # ... and a budget where loop copies (K) and constant-trip loops
    # without checkpoints engage while pauses stay frequent.
    "split_by_lines": {"MCAML_SPLIT_BY_LINES": "1",
                       "MCAML_TICK_COMMANDS": "60", "MCAML_TICK_BUDGET": "6"},
    "unwind_mid": {"MCAML_TICK_COMMANDS": "2000"},
}
# Byte-identity checks against the default build (compiled, not run).
IDENTITY = {
    "no_locs": {"MCAML_NO_LOCS": "1"},
}

CHAIN_LIMIT = 3_000_000
MAX_TICKS = 200

INTERNAL_PAT = re.compile(
    r"Fatal error|exception|Assert_failure|Not_found|Invalid_argument|"
    r"Stack overflow|Failure|internal|Internal|Match_failure|__for|__lam|"
    r"\$r\d|param_\d|Division_by_zero")


def compile_src(src, env_extra, outdir):
    env = dict(os.environ)
    for k in list(env):
        if k.startswith("MCAML_"):
            del env[k]
    env.update(env_extra)
    r = subprocess.run([MCAML, "-o", outdir], input=src.encode(), env=env,
                       capture_output=True, timeout=60)
    # Top-level arrays with a permanent heap cell, in the order of the cells.
    names = (re.findall(r"^let (\w+) = \[\|", src, re.M)
             if env_extra.get("MCAML_NO_FIXED_REFS")
             else re.findall(r"^\[array\] (\w+): ", r.stderr.decode(errors="replace"), re.M))
    with open(os.path.join(outdir, "permanent.txt"), "w") as f:
        f.write(" ".join(names))
    err = "\n".join(l for l in r.stderr.decode(errors="replace").splitlines()
                    if not l.startswith("Generated ") and not l.startswith("["))
    return r.returncode, err


def read_files(outdir, strip_comments=False):
    out = {}
    for root, _, names in os.walk(outdir):
        for n in names:
            if not n.endswith(".mcfunction"):
                continue
            p = os.path.join(root, n)
            with open(p) as f:
                text = f.read()
            if strip_comments:
                text = "".join(l for l in text.splitlines(True) if not l.startswith("#"))
            out[os.path.relpath(p, outdir)] = text
    return out


def sim_run(outdir, entry, args):
    """Run one entry on a fresh world. Returns a dict observation."""
    sim.DIR = outdir
    w = sim.World(chain_limit=CHAIN_LIMIT)
    if os.path.exists(os.path.join(outdir, "__globals_init.mcfunction")):
        sim.run_function(w, "__globals_init")
    for i, a in enumerate(args):
        w.scores[f"param_{i}"] = a
    err = None
    final = False
    try:
        sim.run_function(w, entry)
        ticks = 0
        ret = w.scores.get("$ret")
        # A paused build finishes the call on a later tick:
        # read $ret once every scheduled resume has run.
        unwind = os.path.exists(os.path.join(outdir, "__resume.mcfunction"))
        limit = 1_000_000 if unwind else MAX_TICKS
        while w.scheduled and ticks < limit:
            todo, w.scheduled = w.scheduled, []
            for t in (dict.fromkeys(todo) if unwind else todo):
                sim.run_function(w, t)
            ticks += 1
        if unwind:
            ret = w.scores.get("$ret")
            final = True
    except Exception as e:      # sim crash on emitted code is a finding
        err = f"{type(e).__name__}: {e}"
        ret, ticks = None, 0
    heap = w.storage.get("mcaml:heap", {})
    globs = {k[4:]: v for k, v in heap.items() if k.startswith("__g_")}
    # A message ends a line; the oracle has the text as OCaml prints it.
    # (No generated string holds a newline.)
    chat = "\n".join(str(m) for m in w.chat)
    kept = len(w.storage.get("mcaml:rt", {}).get("lits", ()))
    cells = w.storage.get("mcaml:objpool", {}).get("cells", [])
    if kept and len(cells) > kept and not w.chain_aborts and err is None \
            and (unwind or not ticks):
        err = f"{len(cells) - kept} heap cells left"
    with open(os.path.join(outdir, "permanent.txt")) as f:
        for i, name in enumerate(f.read().split()):
            globs[name] = cells[i]["a"] if i < len(cells) else None
    return {"ret": ret, "say": list(w.say), "globals": globs, "chat": chat,
            "aborted": bool(w.chain_aborts), "ticks": ticks, "err": err,
            "final_ret": final}


def inputs_for(seed):
    rng = random.Random(seed * 7919 + 17)
    vs = [(0, 0, 0)]
    vs.append(tuple(rng.randint(-10, 10) for _ in range(3)))
    vs.append(tuple(rng.choice([rng.randint(-100000, 100000), 2147483647,
                                -2147483648, rng.randint(-3, 3)]) for _ in range(3)))
    return vs


class Result:
    """Outcome of checking one program."""

    def __init__(self):
        self.status = "ok"       # ok | skip | finding | reject
        self.kind = None         # finding kind
        self.detail = ""
        self.configs = []        # diverging configs
        self.where = None        # (entry, args) of the first divergence


def obs_eq(o, ref):
    """Compare a sim observation with a reference (oracle or another sim).
    $ret is ignored once a run spilled into later ticks (it is clobbered by
    design across tick boundaries); globals compare only where both have them."""
    if o["err"] or ref.get("err"):
        return o["err"] == ref.get("err")
    if o["say"] != ref["say"] or o["chat"] != ref["chat"]:
        return False
    # An unwinding build's $ret is the call's real result even after a
    # pause (its resume finishes the call): compare it too.
    o_ret_ok = not o.get("ticks") or o.get("final_ret")
    r_ret_ok = not ref.get("ticks") or ref.get("final_ret")
    if o_ret_ok and r_ret_ok and o["ret"] != ref["ret"]:
        return False
    for k, v in ref["globals"].items():
        if k in o["globals"] and o["globals"][k] != v:
            return False
    return True


def fmt_obs(o):
    s = f"ret={o['ret']} say={o['say']} globals={o['globals']}"
    if o["chat"]:
        s += f" chat={o['chat']!r}"
    if o.get("ticks"):
        s += f" ticks={o['ticks']}"
    if o.get("err"):
        s += f" err={o['err']}"
    return s


def check(prog, seed, configs=None, entries=None, inputs=None, use_oracle=True,
          keep_dir=None):
    """Compile + run + compare. Returns a Result."""
    res = Result()
    configs = configs or list(CONFIGS)
    src = mcast.print_program(prog)
    entries = entries or prog.entries
    inputs = inputs or inputs_for(seed)

    # oracle first: cheap, and filters runaway programs
    oracle_obs = {}
    if use_oracle:
        for e in entries:
            for args in inputs:
                try:
                    ret, says, globs, steps, chat = oracle.run(prog, e, args)
                except oracle.Budget:
                    res.status, res.detail = "skip", "oracle budget"
                    return res
                except RecursionError:
                    res.status, res.detail = "skip", "oracle recursion"
                    return res
                except Exception as ex:
                    res.status = "reject"
                    res.detail = f"oracle error {type(ex).__name__}: {ex}"
                    return res
                oracle_obs[(e, args)] = {"ret": ret, "say": says, "globals": globs,
                                         "chat": chat[:-1] if chat[-1:] == "\n" else chat,
                                         "err": None, "ticks": 0}

    tmp = keep_dir or tempfile.mkdtemp(prefix="mcfuzz_")
    try:
        dirs = {}
        for c in configs:
            d = os.path.join(tmp, c)
            os.makedirs(d, exist_ok=True)
            rc, err = compile_src(src, CONFIGS[c], d)
            if rc != 0:
                if c == "default":
                    res.status = "finding" if INTERNAL_PAT.search(err) else "reject"
                    res.kind = "compile-crash" if res.status == "finding" else None
                    res.detail = err
                    res.configs = ["default"]
                    return res
                res.status, res.kind = "finding", "compile-fail-config"
                res.configs = [c]
                res.detail = f"[{c}] {err}"
                return res
            dirs[c] = d

        # byte-identity invariants
        if "default" in dirs:
            base = read_files(dirs["default"])
            if "debug" in dirs:
                dbg = read_files(dirs["debug"], strip_comments=True)
                dbg.pop("debuginfo.json", None)
                if dbg != base:
                    diff = sorted(set(k for k in set(dbg) | set(base) if dbg.get(k) != base.get(k)))
                    res.status, res.kind, res.configs = "finding", "debuginfo-not-identical", ["debug"]
                    res.detail = f"files differ: {diff[:5]}"
                    return res
            for name, env in IDENTITY.items():
                if configs != list(CONFIGS):
                    break
                d = os.path.join(tmp, name)
                os.makedirs(d, exist_ok=True)
                rc, err = compile_src(src, env, d)
                if rc != 0 or read_files(d) != base:
                    res.status, res.kind, res.configs = "finding", f"{name}-not-identical", [name]
                    res.detail = err if rc else "files differ"
                    return res

        # run
        diverging = {}
        for e in entries:
            for args in inputs:
                obs = {c: sim_run(dirs[c], e, args) for c in dirs}
                if any(o["aborted"] for o in obs.values()):
                    continue          # inconclusive: chain limit reached
                ref = oracle_obs.get((e, args), obs.get("default"))
                for c, o in obs.items():
                    if o["err"] or not obs_eq(o, ref):
                        if c not in diverging:
                            diverging[c] = (e, args, o, ref)
        if diverging:
            res.status = "finding"
            res.configs = sorted(diverging)
            if any(o[2]["err"] for o in diverging.values()):
                res.kind = "sim-crash"
            elif "default" in diverging or len(diverging) == len(dirs):
                res.kind = "oracle-mismatch"
            else:
                res.kind = "config-divergence"
            c0 = "default" if "default" in diverging else res.configs[0]
            e, args, o, ref = diverging[c0]
            res.where = (e, args)
            lines = [f"entry {e}{args}", f"  expected: {fmt_obs(ref)}"]
            for c, (e2, a2, o2, _) in sorted(diverging.items()):
                lines.append(f"  {c:12s} {e2}{a2}: {fmt_obs(o2)}")
            res.detail = "\n".join(lines)
        return res
    finally:
        if keep_dir is None:
            shutil.rmtree(tmp, ignore_errors=True)
        sim._FUNCS.clear()
        sim._FRESH.clear()
        if len(sim._OPS) > 200_000:
            sim._OPS.clear()


def signature(res):
    return (res.kind, tuple(res.configs))


def report(outdir, seed, prog, res, shrunk=None, shrunk_res=None):
    os.makedirs(outdir, exist_ok=True)
    stem = os.path.join(outdir, f"{res.kind}-{seed}")
    with open(stem + ".orig.mcaml", "w") as f:
        f.write(mcast.print_program(prog))
    final = shrunk or prog
    fres = shrunk_res or res
    with open(stem + ".mcaml", "w") as f:
        f.write(mcast.print_program(final))
    with open(stem + ".txt", "w") as f:
        f.write(f"seed {seed}\nkind {fres.kind}\nconfigs {' '.join(fres.configs)}\n")
        if fres.where:
            f.write(f"where {fres.where[0]}{fres.where[1]}\n")
        f.write(fres.detail + "\n")
    return stem


def one(seed, size, outdir, do_shrink, shrink_time):
    prog = gen.generate(seed, size)
    res = check(prog, seed)
    out = {"seed": seed, "status": res.status, "kind": res.kind,
           "configs": res.configs, "detail": res.detail[:400]}
    if res.status == "finding":
        shrunk = sres = None
        if do_shrink:
            import shrink
            shrunk, sres = shrink.shrink(prog, seed, res, time_budget=shrink_time)
        out["stem"] = report(outdir, seed, prog, res, shrunk, sres)
        if sres is not None:
            out["kind"], out["configs"] = sres.kind, sres.configs
    elif res.status == "reject":
        rd = os.path.join(outdir, "rejects")
        os.makedirs(rd, exist_ok=True)
        with open(os.path.join(rd, f"{seed}.mcaml"), "w") as f:
            f.write(mcast.print_program(prog))
            f.write("\n(* " + res.detail.replace("*)", "* )")[:2000] + " *)\n")
    return out


EXPECT_RE = re.compile(r"\(\*\s*expect:\s*(\w+)\(([^)]*)\)\s+ret=(-?\d+)(?:\s+say=(\S*))?\s*\*\)")


def regress(paths):
    """Fuzzer-found regression programs: each file carries one or more
    `(* expect: ENTRY(a, b, c) ret=N [say=s1,s2] *)` lines; every build
    configuration must produce exactly that. Returns the failure count."""
    fails = 0
    for path in paths:
        src = open(path).read()
        exps = EXPECT_RE.findall(src)
        if not exps:
            print(f"REGRESS {path}: no `(* expect: ... *)` line")
            fails += 1
            continue
        tmp = tempfile.mkdtemp(prefix="mcfuzz_reg_")
        try:
            for c, env in CONFIGS.items():
                d = os.path.join(tmp, c)
                os.makedirs(d)
                rc, err = compile_src(src, env, d)
                if rc != 0:
                    print(f"REGRESS FAIL {os.path.basename(path)} [{c}]: compile error: {err}")
                    fails += 1
                    continue
                for entry, args, ret, says in exps:
                    a = [int(x) for x in args.replace(" ", "").split(",") if x]
                    o = sim_run(d, entry, a)
                    want_say = [x for x in (says or "").split(",") if x]
                    if o["err"] or o["ret"] != int(ret) or (says is not None and says != "" and o["say"] != want_say) \
                            or (says == "" and o["say"]):
                        print(f"REGRESS FAIL {os.path.basename(path)} [{c}] {entry}{tuple(a)}: "
                              f"{fmt_obs(o)} (want ret={ret} say={want_say})")
                        fails += 1
        finally:
            shutil.rmtree(tmp, ignore_errors=True)
            sim._FUNCS.clear()
    return fails


def _worker(args):
    seed, size, outdir, do_shrink, shrink_time = args
    try:
        return one(seed, size, outdir, do_shrink, shrink_time)
    except Exception as e:  # noqa: BLE001 - a fuzzer bug must not kill the run
        import traceback
        return {"seed": seed, "status": "fuzzer-error",
                "detail": traceback.format_exc()[-800:]}


def main():
    ap = argparse.ArgumentParser(description=__doc__,
                                 formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("--seed", type=int, default=0)
    ap.add_argument("--count", type=int, default=100)
    ap.add_argument("--seeds", default=None, help="comma-separated explicit seed list (overrides --seed/--count)")
    ap.add_argument("--time", type=float, default=None, help="stop after T seconds")
    ap.add_argument("--jobs", type=int, default=1)
    ap.add_argument("--size", type=float, default=1.0)
    ap.add_argument("--out", default=None, help="repro directory (default: a new temp dir)")
    ap.add_argument("--no-shrink", action="store_true")
    ap.add_argument("--shrink-time", type=float, default=300)
    ap.add_argument("--quiet", action="store_true")
    ap.add_argument("--print", type=int, default=None, metavar="SEED",
                    help="print the program for SEED and exit")
    ap.add_argument("--regress", nargs="*", default=None, metavar="FILE",
                    help="check fuzzer regression programs (default: tools/fuzz/regress/*.mcaml) and exit")
    args = ap.parse_args()

    if args.regress is not None:
        files = args.regress or sorted(
            os.path.join(HERE, "regress", f) for f in os.listdir(os.path.join(HERE, "regress"))
            if f.endswith(".mcaml"))
        n_fail = regress(files)
        print(f"fuzz regress: {len(files)} programs x {len(CONFIGS)} builds, "
              f"{'all passed' if not n_fail else f'{n_fail} failure(s)'}")
        return 1 if n_fail else 0

    if args.print is not None:
        sys.stdout.write(mcast.print_program(gen.generate(args.print, args.size)))
        return 0
    outdir = args.out or tempfile.mkdtemp(prefix="mcaml_fuzz_")
    os.makedirs(outdir, exist_ok=True)
    t0 = time.time()
    seeds = ([int(x) for x in args.seeds.split(",")] if args.seeds
             else range(args.seed, args.seed + args.count))
    work = ((s, args.size, outdir, not args.no_shrink, args.shrink_time) for s in seeds)
    stats = {}
    findings = []
    n = 0

    def handle(r):
        nonlocal n
        n += 1
        stats[r["status"]] = stats.get(r["status"], 0) + 1
        if r["status"] in ("finding", "fuzzer-error"):
            findings.append(r)
            print(f"[{r['seed']}] {r['status']} {r.get('kind')} {' '.join(r.get('configs') or [])}"
                  f" -> {r.get('stem', '')}", flush=True)
            if r["status"] == "fuzzer-error":
                print(r["detail"], flush=True)
        elif n % (1000 if args.quiet else 100) == 0:
            print(f"  {n} programs, {time.time() - t0:.0f}s, {stats}", flush=True)

    if args.jobs > 1:
        import multiprocessing as mp
        with mp.Pool(args.jobs) as pool:
            for r in pool.imap_unordered(_worker, work):
                handle(r)
                if args.time and time.time() - t0 > args.time:
                    pool.terminate()
                    break
    else:
        for w in work:
            handle(_worker(w))
            if args.time and time.time() - t0 > args.time:
                break
    print(f"fuzz: {n} programs in {time.time() - t0:.0f}s: {stats}; repros in {outdir}")
    return 1 if findings else 0


if __name__ == "__main__":
    sys.exit(main())
