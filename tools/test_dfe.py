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
MineTorch LUT bloat: only sigmoid's LUT may survive), `pub fun` ==
`-e`, MCAML_ENTRIES == `-e`, and unknown-entry / template-entry errors.

Usage:  python3 tools/test_dfe.py [--quick]
Run under MCAML_NESTED_FILES=1 / MCAML_OUTLINE_ARMS=1 to check those
layouts (files are found recursively; references may be paths).
--quick tests only one entry function per suite.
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
FUN = re.compile(r"^(?:pub\s+)?fun\s+([A-Za-z_][A-Za-z0-9_]*)\s*\(([^)]*)\)",
                 re.M)
SHRINKS = {"__globals_init", "apply", "rt/apply"}

failures = []


def fail(msg):
    failures.append(msg)
    print("FAIL " + msg)


def build(src: bytes, outdir: str, args=(), env=None):
    r = subprocess.run([MCAML, "-o", outdir, *args], input=src,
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
    return sorted({(f, m.group(1).decode()) for f, body in files.items()
                   for m in REF.finditer(body)
                   if m.group(1).decode() not in files})


def user_funs(src: str):
    """[(name, runnable_param_values or None, is_template)]"""
    out = []
    for m in FUN.finditer(src):
        name, params = m.group(1), m.group(2).strip()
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
        out.append((name, vals if runnable else None, template))
    return out


def world_after(outdir: str, fn: str, params: list):
    sim.DIR = outdir
    w = sim.World(chain_limit=300_000)
    # Chain-limit warnings are compared via chain_aborts, not printed.
    with contextlib.redirect_stderr(io.StringIO()):
        return _world_after(w, outdir, fn, params)


def _world_after(w, outdir: str, fn: str, params: list):
    try:
        if os.path.exists(os.path.join(outdir, "__globals_init.mcfunction")):
            sim.run_function(w, "__globals_init")
        for i, v in enumerate(params):
            w.scores[f"param_{i}"] = v
        sim.run_function(w, fn)
        err = None
    except Exception as e:  # noqa: BLE001 — compared, not judged
        err = f"{type(e).__name__}: {e}"
    # Globals only the pruned-away functions read are not initialized
    # in the pruned build; everything else in the heap must match.
    heap = {k: v for k, v in (w.storage.get("mcaml:heap") or {}).items()
            if not k.startswith("__g_")}
    storage = {k: v for k, v in w.storage.items() if k != "mcaml:heap"}
    return {"ret": w.scores.get("$ret"), "scores": w.scores, "say": w.say,
            "viz": w.viz, "scheduled": w.scheduled,
            "aborts": [(a.get("function"), a.get("at")) for a in
                       w.chain_aborts],
            "heap": heap, "storage": storage, "err": err}


def check_pruned(label, full: dict, pruned: dict, roots):
    d = dangling(pruned)
    if d:
        fail(f"{label}: dangling references {d[:5]}")
    for name, body in pruned.items():
        if name not in full:
            fail(f"{label}: new file {name}")
        elif body != full[name] and name not in SHRINKS:
            fail(f"{label}: file {name} differs from the unpruned build")
    for r in roots:
        if r not in pruned:
            fail(f"{label}: entry file {r} missing")


def run_suite(sources, label, checker, quick, tmp):
    src_bytes = b"".join(open(os.path.join(REPO, s), "rb").read()
                         for s in sources)
    src = src_bytes.decode()
    funs = user_funs(src)
    full_dir = os.path.join(tmp, label, "full")
    rc, err = build(src_bytes, full_dir)
    if rc != 0:
        fail(f"{label}: unpruned build failed: {err}")
        return
    full = read_files(full_dir)
    pre = dangling(full)
    if pre:
        fail(f"{label}: unpruned build already dangles: {pre[:5]}")

    names = [n for n, _, _ in funs if n in full]
    # Every user function as an entry: the suite's checker must pass.
    all_dir = os.path.join(tmp, label, "all")
    rc, err = build(src_bytes, all_dir, ["-e", ",".join(names)])
    if rc != 0:
        fail(f"{label}: all-entries build failed: {err}")
    else:
        alls = read_files(all_dir)
        check_pruned(f"{label}[all]", full, alls, names)
        c = subprocess.run(["python3", os.path.join(REPO, checker), all_dir],
                           capture_output=True)
        if c.returncode != 0:
            fail(f"{label}[all]: checker failed:\n"
                 + c.stdout.decode()[-1500:])
        print(f"  {label}: all {len(names)} entries: "
              f"{len(alls)}/{len(full)} files kept")

    runnable = [(n, v) for n, v, _ in funs if v is not None and n in full]
    small = [n for n, _ in runnable[-2:]]
    if small:
        sm_dir = os.path.join(tmp, label, "small")
        rc, err = build(src_bytes, sm_dir, ["-e", ",".join(small)])
        if rc != 0:
            fail(f"{label}: small-set build failed: {err}")
        else:
            sm = read_files(sm_dir)
            check_pruned(f"{label}[{','.join(small)}]", full, sm, small)
            for n, v in runnable[-2:]:
                if world_after(sm_dir, n, v) != world_after(full_dir, n, v):
                    fail(f"{label}[small]: {n} behaves differently")
            print(f"  {label}: entries {small}: "
                  f"{len(sm)}/{len(full)} files kept")

    singles = funs[:1] if quick else funs

    def one(entry):
        name, vals, template = entry
        d = os.path.join(tmp, label, "e_" + name)
        return entry, d, build(src_bytes, d, ["-e", name])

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
            a, b = world_after(full_dir, name, vals), world_after(d, name, vals)
            if a != b:
                diff = [k for k in a if a[k] != b[k]]
                fail(f"{tag}: differs from unpruned in {diff} "
                     f"(ret {a['ret']} vs {b['ret']})")
        shutil.rmtree(d, ignore_errors=True)
    print(f"  {label}: {len(singles)} single-entry builds, "
          f"{n_run} run and compared")


MATH_USER = b"""
fun act (x: int) : int = to_int(sigmoid_fixed(to_float(x)))
fun main () : int = act(2) + act(0 - 1)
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
    if world_after(full_dir, "main", []) != world_after(pr_dir, "main", []):
        fail("math: main behaves differently when pruned")

    # Debug builds: debuginfo.json lists only the surviving functions.
    dbg_dir = os.path.join(tmp, "m_dbg")
    build(src, dbg_dir, ["-e", "main"], {"MCAML_DEBUG_INFO": "1"})
    import json
    with open(os.path.join(dbg_dir, "debuginfo.json")) as f:
        fns = set(json.load(f)["functions"])
    if not fns or not fns <= set(read_files(dbg_dir)):
        fail(f"math: debuginfo.json lists pruned functions {sorted(fns)}")

    # MCAML_ENTRIES and `pub fun` give the same build as -e.
    env_dir = os.path.join(tmp, "m_env")
    build(src, env_dir, env={"MCAML_ENTRIES": "main"})
    if read_files(env_dir) != pr:
        fail("MCAML_ENTRIES=main differs from -e main")
    pub_dir = os.path.join(tmp, "m_pub")
    rc, err = build(src.replace(b"\nfun main", b"\npub fun main"), pub_dir)
    if rc != 0 or read_files(pub_dir) != pr:
        fail(f"pub fun main differs from -e main (rc={rc}) {err}")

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
    print("  fixed cases done")


def main() -> int:
    quick = "--quick" in sys.argv
    os.chdir(REPO)
    tmp = tempfile.mkdtemp(prefix="mcaml_dfe_")
    try:
        fixed_cases(tmp)
        for sources, label, checker in SUITES:
            run_suite(sources, label, checker, quick, tmp)
    finally:
        shutil.rmtree(tmp, ignore_errors=True)
    if failures:
        print(f"DFE FAILED ({len(failures)} failures)")
        return 1
    print("DFE PASSED (entry points + dead-function elimination)")
    return 0


if __name__ == "__main__":
    sys.exit(main())
