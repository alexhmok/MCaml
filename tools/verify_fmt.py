#!/usr/bin/env python3
"""Formatter gate (PRODUCTION_PLAN 6f): run mcamlfmt over every
git-tracked .mcaml in the repo and check, per file:

  1. idempotence      fmt(fmt(x)) == fmt(x)
  2. semantics        fmt(x) compiles (default build) to byte-identical
                      .mcfunction output as x, with the same exit code;
                      also `mcamlfmt --verify` (same AST modulo locations)
  3. comments         the multiset of comment texts is unchanged
                      (scanned here independently of the OCaml lexer)

plus a comment fuzz: FUZZ variants of the corpus with comments inserted
at random whitespace positions (fixed seed) must pass `--verify`
(same AST, same comments, idempotent).

Files that do not parse are skipped, provided the compiler rejects them
too. Run from anywhere; needs `dune build` first. Exit 1 on any failure.
Builds into private temp folders (parallel-safe).
"""
import collections
import os
import random
import re
import subprocess
import sys
import tempfile

REPO = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
FMT = os.path.join(REPO, "_build", "default", "fmt", "mcamlfmt.exe")
MCAML = os.path.join(REPO, "_build", "default", "src", "main.exe")


def string_end(src: str, i: int) -> int:
    """Offset after the string literal that opens at i."""
    i += 1
    while i < len(src) and src[i] != '"':
        i += 2 if src[i] == "\\" else 1
    return i + 1


# A quoted character in a comment; the only ones that matter hold a `"`.
_CHAR = re.compile(r"'(?:[^\\'\n]|\\.)'")


def comment_end(src: str, i: int) -> int:
    """Offset after the comment that opens at i. As in OCaml, comments
    nest, and a string or quoted character in one hides its contents."""
    depth, i, n = 1, i + 2, len(src)
    while i < n:
        if src.startswith("(*", i):
            depth, i = depth + 1, i + 2
        elif src.startswith("*)", i):
            depth, i = depth - 1, i + 2
            if depth == 0:
                return i
        elif src[i] == '"':
            i = string_end(src, i)
        elif src[i] == "'" and (m := _CHAR.match(src, i)):
            i = m.end()
        else:
            i += 1
    raise ValueError("unterminated comment")


def comments(src: str) -> list:
    """Comment texts, mirroring lexer.mll."""
    out, i, n = [], 0, len(src)
    while i < n:
        if src.startswith("(*", i):
            j = comment_end(src, i)
            out.append(src[i:j])
            i = j
        elif src[i] == '"':
            i = string_end(src, i)
        else:
            i += 1
    return out


def code_gaps(src: str) -> list:
    """Whitespace offsets outside strings and comments."""
    out, i, n = [], 0, len(src)
    while i < n:
        if src.startswith("(*", i):
            i = comment_end(src, i)
        elif src[i] == '"':
            i = string_end(src, i)
        else:
            if src[i] in " \n":
                out.append(i)
            i += 1
    return out


FUZZ = 150


def fuzz(sources: list, tmp: str) -> list:
    rng = random.Random(6)
    bad = []
    for t in range(FUZZ):
        path, src = rng.choice(sources)
        gaps = code_gaps(src)
        for k, p in enumerate(sorted(rng.sample(gaps, min(len(gaps), rng.randint(1, 30))),
                                     reverse=True)):
            c = f"(* f{k} *)"
            if rng.random() < 0.3:
                c = "\n" + c + "\n"
            src = src[:p] + " " + c + " " + src[p:]
        fpath = os.path.join(tmp, f"fuzz{t}.mcaml")
        with open(fpath, "w") as f:
            f.write(src)
        v = subprocess.run([FMT, "--verify", fpath], capture_output=True)
        if v.returncode != 0:
            bad.append(f"comment fuzz of {path} ({fpath}): "
                       f"{(v.stdout + v.stderr).decode().strip()}")
    return bad


def tree(d: str) -> dict:
    files = {}
    for root, _, names in os.walk(d):
        for name in names:
            p = os.path.join(root, name)
            with open(p, "rb") as f:
                # formatting moves code, so the line that an `assert` or a
                # bad string position names may change
                files[os.path.relpath(p, d)] = re.sub(
                    rb'(\[MCaml\] [^"]*?)(?::|\\u003a)\d+', rb"\1", f.read())
    return files


def compile_src(src: bytes, cwd: str, out: str):
    r = subprocess.run([MCAML, "-o", out], input=src, cwd=cwd,
                       capture_output=True)
    return r.returncode, tree(out) if r.returncode == 0 else {}


def main() -> int:
    os.chdir(REPO)
    for exe in (FMT, MCAML):
        if not os.path.exists(exe):
            print(f"missing {exe}: run `dune build` first")
            return 1
    files = subprocess.run(["git", "ls-files", "*.mcaml"], capture_output=True,
                           text=True, check=True).stdout.split()
    tmp = tempfile.mkdtemp(prefix="mcaml_fmt_")
    bad, checked, skipped = [], 0, 0
    parsable = []
    for k, path in enumerate(files):
        with open(path, "rb") as f:
            orig = f.read()
        r = subprocess.run([FMT, path], capture_output=True)
        cwd = os.path.dirname(os.path.abspath(path))
        if r.returncode != 0:
            rc, _ = compile_src(orig, cwd, os.path.join(tmp, f"{k}_o"))
            if r.returncode == 2 and rc != 0:
                skipped += 1
                continue
            bad.append(f"{path}: mcamlfmt failed: {r.stderr.decode().strip()}")
            continue
        out = r.stdout
        parsable.append((path, orig.decode()))
        problems = []
        again = subprocess.run([FMT], input=out, capture_output=True).stdout
        if again != out:
            problems.append("not idempotent")
        v = subprocess.run([FMT, "--verify", path], capture_output=True)
        if v.returncode != 0:
            problems.append(v.stdout.decode().strip() or "--verify failed")
        c0 = collections.Counter(comments(orig.decode()))
        c1 = collections.Counter(comments(out.decode()))
        if c0 != c1:
            problems.append(f"comments differ: lost {list((c0 - c1).elements())[:3]}"
                            f" gained {list((c1 - c0).elements())[:3]}")
        rc0, t0 = compile_src(orig, cwd, os.path.join(tmp, f"{k}_o"))
        rc1, t1 = compile_src(out, cwd, os.path.join(tmp, f"{k}_f"))
        if rc0 != rc1:
            problems.append(f"compile exit {rc0} -> {rc1}")
        elif t0 != t1:
            diff = sorted(set(t0) ^ set(t1)) or sorted(
                n for n in t0 if t0[n] != t1.get(n))
            problems.append(f"compiled output differs ({len(diff)} files, "
                            f"e.g. {diff[:3]})")
        checked += 1
        bad += [f"{path}: {p}" for p in problems]
    bad += fuzz(parsable, tmp)
    if not bad:
        subprocess.run(["rm", "-rf", tmp])
    for b in bad:
        print("FAIL", b)
    print(f"fmt: {checked} files checked, {skipped} unparsable skipped, "
          f"{FUZZ} comment-fuzz variants, {len(bad)} failures")
    return 1 if bad else 0


if __name__ == "__main__":
    sys.exit(main())
