#!/usr/bin/env python3
"""Entry points + dead-function elimination (PRODUCTION_PLAN 4a).

For every canary suite (verify_canary.SUITES) this builds the default
(unpruned) output and then:

  * one pruned build per user function F (`-e F`):
      - no dangling `function mcaml:X` reference (X must be a file of
        the same build),
      - every kept file is byte-identical to the unpruned build's,
        except __globals_init and apply (which only shrink),
      - F's own file is kept,
      - when F takes only int/float/bool params, running F in sim.py
        (params 3, 3.0, true) leaves the same $ret, scores, say/viz
        output, scheduled continuations, chain aborts and non-global
        storage as running it in the unpruned build,
      - an F with an array/matrix parameter is rejected instead;
  * one build with EVERY user function as an entry: the suite's own sim
    checker must pass on it, plus the same dangling/subset checks;
  * one build with a small entry set (the first two runnable functions).

Plus fixed cases: lib/math.mcaml + a one-function user program (the
MineTorch LUT bloat: only sigmoid's LUT may survive), `pub let` ==
`-e`, MCAML_ENTRIES == `-e`, and unknown-entry / template-entry errors.

Usage:  python3 tools/test_dfe.py [--quick] [--full]
Run under MCAML_NESTED_FILES=1 / MCAML_OUTLINE_ARMS=1 to check those
layouts (files are found recursively; references may be paths).
--quick tests only one entry function per suite. --full (opt-in, a few
minutes) also runs the per-function checks over every repo program,
alone and with lib/math, under default / MCAML_OUTLINE_ARMS / a small
tick budget / MCAML_O0 / MCAML_NESTED_FILES builds.
"""
import concurrent.futures
import contextlib
import io
import os
import re
import shutil
import subprocess
import sys
import tempfile

REPO = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
sys.path.insert(0, os.path.join(REPO, "sim"))
sys.path.insert(0, os.path.join(REPO, "tools"))
import sim  # noqa: E402
from verify_canary import SUITES  # noqa: E402

MCAML = os.path.join(REPO, "mcaml")
REF = re.compile(rb"function mcaml:([A-Za-z0-9_/]+)")
CODE = re.compile(rb"\{tag:-2,code:(\d+)")
# `let f a (b : int) =` at the start of a line, `let rec`/`and` included.
FUN = re.compile(r"^(?:pub\s+)?(?:let(?:\s+rec)?|and)\s+(?!rec\b)([a-z_][A-Za-z0-9_]*)"
                 r"((?:\s+[a-z_][A-Za-z0-9_]*|\s*\([^)]*\))+)[^=\n]*=", re.M)
PARAM = re.compile(r"\(([^)]*)\)|([a-z_][A-Za-z0-9_]*)")
SHRINKS = {"__globals_init", "apply", "rt/apply"}
# The scheduler rewrites every call that may reach a pause, and
# pruning can make a function stop pausing (e.g. `apply` once the lambdas
# that loop are gone), so surviving files legitimately differ; the
# behaviour comparison still holds.
UNWIND = os.environ.get("MCAML_YIELD_UNWIND") != "0"

failures = []


def fail(msg):
    failures.append(msg)
    print("FAIL " + msg)


def build(src: bytes, outdir: str, args=(), env=None, cwd=None):
    r = subprocess.run([MCAML, "-o", outdir, *args], input=src, cwd=cwd,
                       capture_output=True, env=dict(os.environ, **(env or {})))
    return r.returncode, r.stderr.decode()


def read_files(outdir: str) -> dict:
    out = {}
    for root, _, names in os.walk(outdir):
        for n in names:
            if n.endswith(".mcfunction"):
                p = os.path.join(root, n)
                rel = os.path.relpath(p, outdir)[:-len(".mcfunction")]
                with open(p, "rb") as f:
                    out[rel] = f.read()
    return out


def dangling(files: dict) -> list:
    """References to missing files. The closure dispatcher's
    `function mcaml:apply_dispatch_$(code)` needs the file of every code
    a kept file can put into a closure cell."""
    bad = {(f, m.group(1).decode()) for f, body in files.items()
           for m in REF.finditer(body)
           if m.group(1).decode() not in files}
    jumps = {(f, n) for f, n in bad if n.endswith("apply_dispatch_")}
    for f, base in jumps:
        bad.discard((f, base))
        bad |= {(g, base + m.group(1).decode()) for g, body in files.items()
                for m in CODE.finditer(body)
                if base + m.group(1).decode() not in files}
    return sorted(bad)


def user_funs(src: str):
    """[(name, runnable_param_values or None, is_template)]"""
    out = []
    for m in FUN.finditer(src):
        name = m.group(1)
        params = ",".join(a or b for a, b in PARAM.findall(m.group(2)))
        vals, runnable, template = [], True, False
        if params:
            for p in params.split(","):
                ty = p.split(":", 1)[1].strip() if ":" in p else "?"
                if ty.startswith(("arr", "mat")):
                    template = True
                if ty == "int":
                    vals.append(3)
                elif ty == "float":
                    vals.append(3 * 65536)
                elif ty == "bool":
                    vals.append(1)
                else:
                    runnable = False
        # A redefined name (e.g. lib/math prepended to itself) is one
        # function — and one build directory.
        if all(name != o[0] for o in out):
            out.append((name, vals if runnable else None, template))
    return out


def world_after(outdir: str, fn: str, params: list, limit=300_000):
    """World snapshots after running [fn] twice in one world (the second
    run catches per-invocation state: pool resets, tick counters)."""
    sim.DIR = outdir
    w = sim.World(chain_limit=limit)
    # Chain-limit warnings are compared via chain_aborts, not printed.
    with contextlib.redirect_stderr(io.StringIO()):
        err = None
        try:
            if os.path.exists(os.path.join(outdir,
                                           "__globals_init.mcfunction")):
                sim.run_function(w, "__globals_init")
        except Exception as e:  # noqa: BLE001
            err = f"{type(e).__name__}: {e}"
        return [_run_once(w, fn, params, err) for _ in range(2)]


BUDGET_SLOTS = {"$budget", "$budget_now", "$budget_tick", "$budget_fresh"}


def _run_once(w, fn: str, params: list, err):
    try:
        for i, v in enumerate(params):
            w.scores[f"param_{i}"] = v
        if err is None:
            w.scheduled.clear()
            sim.run_function(w, fn)
            # The scheduler: a run that pauses finishes on later
            # ticks; compare finished runs (where they pause follows from
            # pricing, which pruning may change).
            t = 0
            while UNWIND and t < 100000 and any(
                    f.rsplit("/", 1)[-1] == "__resume" for f in w.scheduled):
                todo, w.scheduled = w.scheduled, []
                for f in dict.fromkeys(todo):
                    sim.run_function(w, f)
                t += 1
            if UNWIND:
                w.scheduled = [f for f in w.scheduled
                               if f.rsplit("/", 1)[-1] != "__resume"]
    except Exception as e:  # noqa: BLE001 — compared, not judged
        err = f"{type(e).__name__}: {e}"
    heap = w.storage.get("mcaml:heap") or {}
    storage = {k: v for k, v in w.storage.items() if k != "mcaml:heap"}
    # The scheduler's budget counts commands, and a pruned build
    # runs fewer (its dispatchers have fewer failed guards): compare
    # everything but the budget accounting.
    scores = {k: v for k, v in w.scores.items() if k not in BUDGET_SLOTS}
    return {"ret": w.scores.get("$ret"), "scores": scores,
            "say": list(w.say), "viz": list(w.viz),
            "scheduled": list(w.scheduled),
            "aborts": [(a.get("function"), a.get("at")) for a in
                       w.chain_aborts],
            "heap": repr({k: v for k, v in heap.items()
                          if not k.startswith("__g_")}),
            "globals": {k: repr(v) for k, v in heap.items()
                        if k.startswith("__g_")},
            "storage": repr(storage), "err": err}


def compare_entry(full_dir, pruned_dir, fn, params) -> list:
    """same_behaviour of [fn] in both builds. A pruned build runs fewer
    commands (its apply dispatcher has fewer failed guards), so when a
    run hits the command-chain limit the two stop at different points:
    retry with a much larger limit, and if that still aborts only
    require that both aborted."""
    a = world_after(full_dir, fn, params)
    b = world_after(pruned_dir, fn, params)
    aborted = lambda s: any(r["aborts"] for r in s)  # noqa: E731
    if aborted(a) or aborted(b):
        a = world_after(full_dir, fn, params, 3_000_000)
        b = world_after(pruned_dir, fn, params, 3_000_000)
        if aborted(a) or aborted(b):
            return [] if aborted(a) and aborted(b) else ["aborts"]
    return same_behaviour(a, b)


def same_behaviour(full_snaps, pruned_snaps) -> list:
    """Fields that differ. Every global the pruned build has must equal
    the unpruned one (the pruned build initializes only the vals its
    surviving functions reference, so it may have fewer)."""
    bad = []
    for i, (a, b) in enumerate(zip(full_snaps, pruned_snaps)):
        for k in a:
            if k == "globals":
                if any(a[k].get(g) != v for g, v in b[k].items()):
                    bad.append(f"run{i + 1}.globals")
            elif a[k] != b[k]:
                bad.append(f"run{i + 1}.{k}")
    return bad


def check_pruned(label, full: dict, pruned: dict, roots):
    d = dangling(pruned)
    if d:
        fail(f"{label}: dangling references {d[:5]}")
    for name, body in pruned.items():
        if name not in full:
            # Scheduler files (loop copies, segments, yields) follow from
            # pricing, which depends on which callers survive pruning.
            if not (UNWIND and re.search(
                    r"(__|/)(?:[skweub]\d+|yield)(?:/|$)|__[skweub]\d+$", name)):
                fail(f"{label}: new file {name}")
        elif body != full[name] and name not in SHRINKS and not UNWIND:
            fail(f"{label}: file {name} differs from the unpruned build")
    for r in roots:
        if r not in pruned:
            fail(f"{label}: entry file {r} missing")


def run_suite(sources, label, checker, quick, tmp):
    src_bytes = b"".join(open(os.path.join(REPO, s), "rb").read()
                         for s in sources)
    check_program(src_bytes, label, checker, quick, tmp)


def check_program(src_bytes, label, checker, quick, tmp, env=None,
                  verbose=True, must_compile=True):
    src = src_bytes.decode()
    funs = user_funs(src)
    full_dir = os.path.join(tmp, label, "full")
    rc, err = build(src_bytes, full_dir, env=env)
    if rc != 0:
        if must_compile:
            fail(f"{label}: unpruned build failed: {err}")
        return 0
    full = read_files(full_dir)
    pre = dangling(full)
    if pre:
        fail(f"{label}: unpruned build already dangles: {pre[:5]}")

    names = [n for n, _, _ in funs if n in full]
    # Every user function as an entry: the suite's checker must pass.
    all_dir = os.path.join(tmp, label, "all")
    rc, err = build(src_bytes, all_dir, ["-e", ",".join(names)], env)
    if not names:
        pass
    elif rc != 0:
        fail(f"{label}: all-entries build failed: {err}")
    else:
        alls = read_files(all_dir)
        check_pruned(f"{label}[all]", full, alls, names)
        if checker:
            c = subprocess.run(["python3", os.path.join(REPO, checker),
                                all_dir], capture_output=True)
            if c.returncode != 0:
                fail(f"{label}[all]: checker failed:\n"
                     + c.stdout.decode()[-1500:])
        if verbose:
            print(f"  {label}: all {len(names)} entries: "
              f"{len(alls)}/{len(full)} files kept")

    runnable = [(n, v) for n, v, _ in funs if v is not None and n in full]
    small = [n for n, _ in runnable[-2:]]
    if small:
        sm_dir = os.path.join(tmp, label, "small")
        rc, err = build(src_bytes, sm_dir, ["-e", ",".join(small)], env)
        if rc != 0:
            fail(f"{label}: small-set build failed: {err}")
        else:
            sm = read_files(sm_dir)
            check_pruned(f"{label}[{','.join(small)}]", full, sm, small)
            for n, v in runnable[-2:]:
                bad = compare_entry(full_dir, sm_dir, n, v)
                if bad:
                    fail(f"{label}[small]: {n} behaves differently: {bad}")
            if verbose:
                print(f"  {label}: entries {small}: "
                      f"{len(sm)}/{len(full)} files kept")

    singles = funs[:1] if quick else funs

    def one(entry):
        name, vals, template = entry
        d = os.path.join(tmp, label, "e_" + name)
        return entry, d, build(src_bytes, d, ["-e", name], env)

    with concurrent.futures.ThreadPoolExecutor(8) as ex:
        results = list(ex.map(one, singles))
    n_run = 0
    for (name, vals, template), d, (rc, err) in results:
        tag = f"{label}[-e {name}]"
        # A function compiled only as call-site specializations has no
        # file of its own; naming it as an entry must be an error, and
        # every function that does have a file must be accepted.
        if name not in full:
            if rc != 2 or "not directly invocable" not in err:
                fail(f"{tag}: fileless entry not rejected (rc={rc}) {err}")
            continue
        if rc != 0:
            fail(f"{tag}: build failed: {err}")
            continue
        pr = read_files(d)
        check_pruned(tag, full, pr, [name])
        if vals is not None:
            n_run += 1
            bad = compare_entry(full_dir, d, name, vals)
            if bad:
                fail(f"{tag}: differs from unpruned in {bad}")
        shutil.rmtree(d, ignore_errors=True)
    if verbose:
        print(f"  {label}: {len(singles)} single-entry builds, "
              f"{n_run} run and compared")
    shutil.rmtree(os.path.join(tmp, label), ignore_errors=True)
    return len(singles) + 2


MATH_USER = b"""
let act (x : int) : int = to_int (sigmoid_fixed (to_float x))
let main () : int = act 2 + act (0 - 1)
"""


def fixed_cases(tmp):
    math = open(os.path.join(REPO, "lib/math.mcaml"), "rb").read()
    src = math + MATH_USER
    full_dir, pr_dir = os.path.join(tmp, "m_full"), os.path.join(tmp, "m_pr")
    assert build(src, full_dir)[0] == 0
    rc, err = build(src, pr_dir, ["-e", "main"])
    if rc != 0:
        fail(f"math: -e main failed: {err}")
        return
    full, pr = read_files(full_dir), read_files(pr_dir)
    check_pruned("math[-e main]", full, pr, ["main"])
    off = lambda k: os.environ.get(k) == "1"  # noqa: E731
    o0 = off("MCAML_O0")
    gone = ["exp_fixed", "log_fixed", "tanh_fixed", "gelu_fixed", "relu_f"]
    if not (o0 or off("MCAML_NO_INLINE")):
        gone.append("sigmoid_fixed")   # inlined into act
    for g in gone:
        if g in pr:
            fail(f"math: unreachable {g} kept")
    init = pr.get("__globals_init", b"")
    luts = re.findall(rb"mcaml:heap (__g_\w+) set", init)
    # MCAML_O0 / MCAML_NO_DEADVAL keep every val by design.
    if not (o0 or off("MCAML_NO_DEADVAL")) and luts != [b"__g_sigmoid_lut"]:
        fail(f"math: __globals_init keeps {luts}, want only sigmoid_lut")
    entries = lambda b: len(re.findall(rb"-?\d+", b))  # noqa: E731
    print(f"  math+1 fn: files {len(full)} -> {len(pr)}, __globals_init "
          f"{len(full['__globals_init'])} -> {len(init)} bytes, "
          f"~{entries(full['__globals_init'])} -> ~{entries(init)} ints")
    if compare_entry(full_dir, pr_dir, "main", []):
        fail("math: main behaves differently when pruned")

    # Debug builds: debuginfo.json lists only the surviving functions.
    dbg_dir = os.path.join(tmp, "m_dbg")
    build(src, dbg_dir, ["-e", "main"], {"MCAML_DEBUG_INFO": "1"})
    import json
    with open(os.path.join(dbg_dir, "debuginfo.json")) as f:
        fns = set(json.load(f)["functions"])
    if not fns or not fns <= set(read_files(dbg_dir)):
        fail(f"math: debuginfo.json lists pruned functions {sorted(fns)}")

    # MCAML_ENTRIES and `pub let` give the same build as -e.
    env_dir = os.path.join(tmp, "m_env")
    build(src, env_dir, env={"MCAML_ENTRIES": "main"})
    if read_files(env_dir) != pr:
        fail("MCAML_ENTRIES=main differs from -e main")
    pub_dir = os.path.join(tmp, "m_pub")
    rc, err = build(src.replace(b"\nlet main", b"\npub let main"), pub_dir)
    if rc != 0 or read_files(pub_dir) != pr:
        fail(f"pub let main differs from -e main (rc={rc}) {err}")

    # Errors: exit 2, a clear message, no files.
    for args, env, needle in [
        (["-e", "nope"], None, "unknown entry function 'nope'"),
        ([], {"MCAML_ENTRIES": "main,nope"}, "unknown entry function 'nope'"),
        (["--entry", "dot4_f"], None, "not directly invocable"),
    ]:
        d = os.path.join(tmp, "m_err")
        shutil.rmtree(d, ignore_errors=True)
        rc, err = build(src, d, args, env)
        if rc != 2 or needle not in err or read_files(d):
            fail(f"error case {args or env}: rc={rc} msg={err.strip()!r}")
    # CLI: a missing value or an entry list naming nothing is an error
    # (it used to build unpruned silently).
    for args, env, needle in [
        (["-e"], None, "-e expects a value"),
        (["-e", ""], None, "-e expects a comma-separated list"),
        (["-e", " , "], None, "-e expects a comma-separated list"),
        (["--entry="], None, "--entry expects a comma-separated list"),
        (["--entry", "-o"], None, "--entry expects a value"),
        ([], {"MCAML_ENTRIES": " , "}, "MCAML_ENTRIES expects"),
    ]:
        d = os.path.join(tmp, "m_cli")
        shutil.rmtree(d, ignore_errors=True)
        rc, err = build(src, d, args, env)
        if rc != 2 or needle not in err or read_files(d):
            fail(f"cli case {args or env}: rc={rc} msg={err.strip()!r}")
    # `-o -e main prog`: the walkers used to disagree (out dir "-e",
    # input "prog"); now one parser rejects it.
    r = subprocess.run([MCAML, "-o", "-e", "main", "prog.mcaml"],
                       capture_output=True, cwd=tmp)
    if r.returncode != 2 or b"-o expects a value" not in r.stderr:
        fail(f"cli `-o -e main prog`: rc={r.returncode} {r.stderr!r}")
    # MCAML_ENTRIES= (empty) means unset.
    d = os.path.join(tmp, "m_cli")
    shutil.rmtree(d, ignore_errors=True)
    if build(src, d, env={"MCAML_ENTRIES": ""})[0] != 0 \
            or read_files(d) != full:
        fail("MCAML_ENTRIES='' is not the same as unset")

    # `pub` in an included file is ignored (it used to prune the
    # includer's own functions); `pub` in the top-level file counts.
    inc = os.path.join(tmp, "inc")
    os.makedirs(inc, exist_ok=True)
    with open(os.path.join(inc, "lib1.mcaml"), "w") as f:
        f.write("pub let libf (x : int) : int = x + 1\n")
    with open(os.path.join(inc, "e.mcaml"), "w") as f:
        f.write('include "lib1.mcaml"\nlet main () : int = libf 2\n')
    with open(os.path.join(inc, "e2.mcaml"), "w") as f:
        f.write('include "lib1.mcaml"\npub let main () : int = libf 2\n'
                'let dead () : int = 7\n')
    for prog, via_stdin in (("e.mcaml", False), ("e.mcaml", True)):
        d = os.path.join(inc, "o_e")
        shutil.rmtree(d, ignore_errors=True)
        if via_stdin:
            rc, err = build(open(os.path.join(inc, prog), "rb").read(), d,
                            cwd=inc)
        else:
            rc, err = build(b"", d, [prog], cwd=inc)
        got = sorted(read_files(d))
        if rc != 0 or "main" not in got or "libf" not in got \
                or "`pub` ignored in an included file" not in err:
            fail(f"pub in include ({'stdin' if via_stdin else 'file'}): "
                 f"rc={rc} files={got} {err.strip()!r}")
    d = os.path.join(inc, "o_e2")
    rc, err = build(b"", d, ["e2.mcaml"], cwd=inc)
    got = sorted(read_files(d))
    if rc != 0 or "main" not in got or "dead" in got:
        fail(f"top-level pub with an include: rc={rc} files={got}")

    # A cmd! naming a compiler helper of an otherwise unreachable
    # function (tick_split continuation) must not be kept with its
    # owner's globals dropped: it is rejected.
    bypass = b"""let tbl = [|10;20;30;40|]
let g (i : int) : int =
  let a = tbl.(i) in let b = tbl.(i+1) in let c = a + b in
  let d = c * a in let e = d - b in let h = e * c in
  h + a + b + c + d + e
let f (x : int) : int = cmd! "function mcaml:g__cont1"; 3
"""
    tb = {"MCAML_TICK_BUDGET": "6"}
    d = os.path.join(tmp, "m_bypass")
    rc, err = build(bypass, d, env=tb)
    split = set(read_files(d))
    if rc != 0 or not split & {"g__cont1", "g/cont1"}:   # flat / nested
        fail(f"bypass repro no longer splits g (rc={rc}); adjust the test")
    shutil.rmtree(d, ignore_errors=True)
    rc, err = build(bypass, d, ["-e", "f"], env=tb)
    if rc != 2 or "belongs to function 'g'" not in err or read_files(d):
        fail(f"cmd! naming a dead function's helper: rc={rc} "
             f"files={sorted(read_files(d))} {err.strip()!r}")
    rc, err = build(bypass, d, ["-e", "f,g"], env=tb)
    if rc != 0 or dangling(read_files(d)):
        fail(f"cmd! naming a live function's helper: rc={rc} {err}")
    # Top-level statements run at load, so they stay with any entry set.
    d = os.path.join(tmp, "stmt")
    rc, err = build(b"let log = [| 0 |]\nlet rec h x = if x < 1 then 0 else 2 + h (x - 1)\n"
                    b"let f x = x + 1\nlet g x = x\nlet () = log.(0) <- h 3\n", d, ["-e", "f"])
    files = read_files(d) if rc == 0 else {}
    if (rc != 0 or not {"f", "h", "__main", "__globals_init"} <= set(files)
            or "g" in files or dangling(files)):
        fail(f"top-level statement: rc={rc} files={sorted(files)} {err}")
    print("  fixed cases done")


# --full: every repo program, alone and with lib/math prepended (as
# verify_identical.py enumerates them), under each of these configs.
FULL_CONFIGS = [
    ("default", {}),
    ("outline", {"MCAML_OUTLINE_ARMS": "1"}),
    ("ticks", {"MCAML_TICK_BUDGET": "40", "MCAML_TICK_COMMANDS": "400"}),
    ("o0", {"MCAML_O0": "1"}),
    ("nested", {"MCAML_NESTED_FILES": "1"}),
]


def full_corpus(tmp):
    import glob
    math = open(os.path.join(REPO, "lib/math.mcaml"), "rb").read()
    srcs = sorted(glob.glob(f"{REPO}/scripts/**/*.mcaml", recursive=True)
                  + glob.glob(f"{REPO}/lib/*.mcaml")
                  + glob.glob(f"{REPO}/t/*.mcaml"))
    n_builds = n_programs = 0
    for cfg, env in FULL_CONFIGS:
        for path in srcs:
            raw = open(path, "rb").read()
            rel = os.path.relpath(path, REPO)
            for tag, src in (("alone", raw), ("+math", math + b"\n" + raw)):
                label = f"{cfg}:{rel}:{tag}".replace("/", "_")
                n = check_program(src, label, None, False, tmp, env,
                                  verbose=False, must_compile=False)
                if n:
                    n_programs += 1
                    n_builds += n
        print(f"  --full {cfg}: done ({len(failures)} failures so far)")
    print(f"  --full: {n_programs} program builds, {n_builds} pruned builds")


def main() -> int:
    quick = "--quick" in sys.argv
    os.chdir(REPO)
    tmp = tempfile.mkdtemp(prefix="mcaml_dfe_")
    try:
        fixed_cases(tmp)
        for sources, label, checker in SUITES:
            run_suite(sources, label, checker, quick, tmp)
        if "--full" in sys.argv:
            full_corpus(tmp)
    finally:
        shutil.rmtree(tmp, ignore_errors=True)
    if failures:
        print(f"DFE FAILED ({len(failures)} failures)")
        return 1
    print("DFE PASSED (entry points + dead-function elimination)")
    return 0


if __name__ == "__main__":
    sys.exit(main())
