#!/usr/bin/env python3
"""Byte-identity gate against a baseline revision.

Builds the compiler at BASE (default HEAD) in a temporary git worktree,
then compiles every .mcaml in the repo (scripts/**, lib/, t/) with both
the baseline and the current working-tree build — each program alone
and with lib/math.mcaml prepended, in the default and MCAML_O0 modes —
and requires identical results:

  - same exit code for every compile;
  - for successful compiles, identical stdout and identical emitted
    files (names and bytes).

Failing compiles compare exit codes only, so improved error messages
don't count as differences. Use it for any change that must not alter
output (refactors, diagnostics, metadata); it covers far more programs
than verify_canary.py, but runs no sim checkers.

Usage:
  python3 tools/verify_identical.py [--base REV] [--env K=V ...]
                                    [--new-env K=V ...] [--strip-comments]

--env sets a variable for BOTH binaries (e.g. --env MCAML_NO_LOCS=1;
a baseline that predates the flag ignores it). --new-env sets it for
the current build only, and --strip-comments drops `#` lines from the
current build's files before comparing — together they check that
MCAML_DEBUG_INFO=1 changes nothing but comments:

  python3 tools/verify_identical.py --new-env MCAML_DEBUG_INFO=1 --strip-comments

--unnest maps the current build's MCAML_NESTED_FILES layout back to flat
names first (file paths, `function mcaml:` references and the stdout
`Generated` lines, via sim/layout.py), so

  python3 tools/verify_identical.py --new-env MCAML_NESTED_FILES=1 --unnest

checks that the nested layout changes nothing but file names; a nested
build with a dangling reference or a flat-name clash counts as a mismatch.

Exit 0 iff 0 mismatches.
Run `dune build` first so the current binary is up to date.
"""
import argparse
import glob
import json
import os
import shutil
import subprocess
import sys
import re
import tempfile

REPO = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
sys.path.insert(0, os.path.join(REPO, "sim"))
import layout  # noqa: E402
CURRENT = os.path.join(REPO, "_build/default/src/main.exe")


def build_baseline(rev: str, workdir: str) -> str:
    wt = os.path.join(workdir, "base")
    subprocess.run(["git", "-C", REPO, "worktree", "add", "--detach", wt, rev],
                   check=True, capture_output=True)
    try:
        subprocess.run(["dune", "build", "src/main.exe"], cwd=wt, check=True,
                       capture_output=True)
        exe = os.path.join(workdir, "mcaml_base")
        shutil.copy(os.path.join(wt, "_build/default/src/main.exe"), exe)
        return exe
    finally:
        subprocess.run(["git", "-C", REPO, "worktree", "remove", "--force", wt],
                       capture_output=True)


def run(binary, src, env, cwd, workdir, unnest=False):
    out = tempfile.mkdtemp(dir=workdir)
    r = subprocess.run([binary, "-o", out], input=src, capture_output=True,
                       env=env, cwd=cwd)
    stdout = r.stdout
    if unnest and r.returncode == 0:
        flat = tempfile.mkdtemp(dir=workdir)
        try:
            dangling = layout.normalize(out, flat)
        except ValueError as e:
            dangling = [f"clash: {e}"]
        if dangling:
            print(f"  nested-layout problems: {dangling[:4]}")
            stdout += b"\n<dangling>"
        shutil.rmtree(out)
        out_name = out
        out = flat
        stdout = re.sub(rb"(Generated )(\S+)(\.mcfunction)",
                        lambda m: m.group(1) + out_name.encode() + b"/"
                        + layout.unnest(os.path.relpath(
                            m.group(2).decode(), out_name)).encode()
                        + m.group(3), stdout)
        stdout = stdout.replace(out_name.encode(), b"<OUT>")
    files = {}
    for root, _, names in os.walk(out):
        for n in names:
            p = os.path.join(root, n)
            files[os.path.relpath(p, out)] = open(p, "rb").read()
    files = dict(sorted(files.items()))
    shutil.rmtree(out)
    return r.returncode, stdout.replace(out.encode(), b"<OUT>"), files, r.stderr


def manifest_compare(a, b, unnest):
    """manifest.json: dropped when the base build predates it; otherwise
    compared as JSON, with the working tree's names unnested under
    --unnest (a nested build's manifest names nested paths)."""
    fa, fb = a[2], b[2]
    if "manifest.json" not in fb:
        return a, b
    if "manifest.json" not in fa:
        fb = {k: v for k, v in fb.items() if k != "manifest.json"}
        return a, (b[0], b[1], fb, b[3])
    mb = json.loads(fb["manifest.json"])
    if unnest:
        for e in mb["entries"]:
            e["file"] = layout.unnest(e["file"])
            e["schedules"] = [layout.unnest(x) for x in e["schedules"]]
        mb["scheduled"] = [layout.unnest(x) for x in mb["scheduled"]]
    same = json.loads(fa["manifest.json"]) == mb
    fb = dict(fb, **{"manifest.json": fa["manifest.json"] if same
                     else fb["manifest.json"]})
    return a, (b[0], b[1], fb, b[3])


def main() -> int:
    ap = argparse.ArgumentParser()
    ap.add_argument("--base", default="HEAD")
    ap.add_argument("--env", action="append", default=[])
    ap.add_argument("--new-env", action="append", default=[])
    ap.add_argument("--strip-comments", action="store_true")
    ap.add_argument("--unnest", action="store_true")
    args = ap.parse_args()
    env = dict(os.environ)
    for kv in args.env:
        k, _, v = kv.partition("=")
        env[k] = v
    new_env = dict(kv.partition("=")[::2] for kv in args.new_env)

    if not os.path.exists(CURRENT):
        print("no current build: run `dune build` first")
        return 2
    math = open(os.path.join(REPO, "lib/math.mcaml"), "rb").read()
    srcs = sorted(glob.glob(f"{REPO}/scripts/**/*.mcaml", recursive=True)
                  + glob.glob(f"{REPO}/lib/*.mcaml")
                  + glob.glob(f"{REPO}/t/*.mcaml"))

    workdir = tempfile.mkdtemp(prefix="mcaml_identical_")
    try:
        base = build_baseline(args.base, workdir)
        n = ok = bad = comments = 0
        for path in srcs:
            raw = open(path, "rb").read()
            tag0 = os.path.relpath(path, REPO)
            for label, src in (("alone", raw), ("+math", math + b"\n" + raw)):
                for mode, extra in (("opt", {}), ("O0", {"MCAML_O0": "1"})):
                    n += 1
                    e = dict(env, **extra)
                    cwd = os.path.dirname(path)
                    a = run(base, src, e, cwd, workdir)
                    b = run(CURRENT, src, dict(e, **new_env), cwd, workdir,
                            unnest=args.unnest)
                    if args.strip_comments:
                        stripped = {}
                        for k, v in b[2].items():
                            # MCAML_DEBUG_INFO's variable-map sidecar.
                            if k == "debuginfo.json":
                                continue
                            lines = v.split(b"\n")
                            keep = [l for l in lines if not l.startswith(b"#")]
                            comments += len(lines) - len(keep)
                            stripped[k] = b"\n".join(keep)
                        b = (b[0], b[1], stripped, b[3])
                    a, b = manifest_compare(a, b, args.unnest)
                    tag = f"{tag0} [{label},{mode}]"
                    if a[0] != b[0]:
                        bad += 1
                        print(f"EXIT DIFF {tag}: {a[0]} -> {b[0]}\n"
                              f"  stderr now: {b[3].decode()[:300]!r}")
                    elif a[0] == 0:
                        ok += 1
                        if a[1] != b[1] or a[2] != b[2]:
                            bad += 1
                            diff = sorted(k for k in set(a[2]) | set(b[2])
                                          if a[2].get(k) != b[2].get(k))
                            print(f"OUTPUT DIFF {tag}: {diff[:8]}")
        extra = f", {comments} comment lines stripped" if args.strip_comments else ""
        print(f"{n} compiles ({ok} successful) vs {args.base}: "
              f"{bad} mismatches{extra}")
        return 1 if bad else 0
    finally:
        shutil.rmtree(workdir, ignore_errors=True)


if __name__ == "__main__":
    sys.exit(main())
