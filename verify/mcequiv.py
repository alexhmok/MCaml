#!/usr/bin/env python3
"""Stage-0/1 equivalence checker driver for MCaml `.mcfunction` output.

  mcequiv.py check REFDIR CANDDIR FN [--budget SECS] [--keep] [--no-cache]
                   [--no-cost]
      Decide whether CANDDIR's FN is equivalent to REFDIR's FN (CANDDIR
      overlays REFDIR, so a candidate may replace just FN's file). Prints one
      JSON object: {"verdict": ..., ...}. If no file FN reaches differs
      between the two sides, the verdict is `proved` with "identical": true
      and Lean is not run. `proved`/`refuted` results are cached in
      verify/.cache/, keyed by the checker's sources and the bytes of every
      reachable file on both sides ("cached": true on a hit); --no-cache
      skips both shortcuts. Verdicts:
        proved        Lean checked `Verified refFiles candFiles FN`.
        refuted       bv_decide found inputs on which the observable results
                      differ, CONFIRMED by concrete execution of both sides.
        unconfirmed   bv_decide reported a counterexample that concrete
                      execution does not reproduce (model/encoding issue;
                      never treated as a rejection of the candidate).
        unsafe        a side condition fails (Mcf/Scan.lean): the candidate
                      writes a scratch register the reference never writes,
                      may test an unset score, or uses other storage.
        costlier      proved equivalent, but on some sampled input it costs
                      more against vanilla's command-chain limit than the
                      reference (sim.py's calibrated count); --no-cost
                      skips this.
        unmeasured    proved equivalent, but no sampled run gave a cost to
                      compare; --no-cost skips this.
        timeout       the SAT budget ran out (escalate, do not reject).
        unsupported   a command outside the stage-1 subset (see README).
        effects_mismatch  the two sides' effect sequences (say / storage
                      writes) differ in shape and no concrete witness was
                      found; stage 1 cannot accept such a candidate.
        error         anything else (message included).

  mcequiv.py cases [NAME ...]
      Run verify/cases/*: each has ref/, cand/, and `case.json` with
      {"fn": ..., "expect": <verdict, or "not_proved" for any failed
      proof>, "budget": optional, "cost": false
      to skip the cost check}. Exit 1 on any
      mismatch.

Exit status of `check`: 0 proved, 1 refuted, 2 other.
"""
import hashlib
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
sys.path.insert(0, HERE)
import diff_sim  # noqa: E402
MCVERIFY = os.path.join(HERE, ".lake", "build", "bin", "mcverify")
LAKE = os.path.expanduser("~/.elan/bin/lake")
WORK = os.path.join(HERE, "work")
_LEAN_ENV = None


def lean_cmd():
    """`lean` with lake's environment, run directly: `lake env lean` under a
    timeout leaves lean running when lake is killed."""
    global _LEAN_ENV
    if _LEAN_ENV is None:
        r = subprocess.run([LAKE, "env", "printenv"], cwd=HERE, capture_output=True,
                           text=True, check=True)
        env = dict(os.environ)
        for line in r.stdout.splitlines():
            k, _, v = line.partition("=")
            if k in ("LEAN_PATH", "LEAN_SYSROOT", "PATH", "LD_LIBRARY_PATH",
                     "DYLD_LIBRARY_PATH"):
                env[k] = v
        lean = subprocess.run([LAKE, "env", "which", "lean"], cwd=HERE,
                              capture_output=True, text=True, check=True).stdout.strip()
        _LEAN_ENV = (lean, env)
    return _LEAN_ENV


def run_lean(path: str, wall: int):
    """Run lean on `path`; returns (rc, output) or None on timeout (the
    process group is killed)."""
    lean, env = lean_cmd()
    p = subprocess.Popen([lean, path], cwd=HERE, env=env, stdout=subprocess.PIPE,
                         stderr=subprocess.STDOUT, start_new_session=True)
    # Bytes, not text: a killed lean can stop in the middle of a character.
    try:
        out, _ = p.communicate(timeout=wall)
        return p.returncode, out.decode("utf-8", "replace")
    except subprocess.TimeoutExpired:
        os.killpg(p.pid, 9)
        p.communicate()
        return None

U32 = 1 << 32


def signed(v: int) -> int:
    v %= U32
    return v - U32 if v >= 1 << 31 else v


def run_evals(d: str, fn: str, assigns: list) -> list:
    """Final (slots, effects) of `fn` from each state, None where it does not
    finish. Lists ride along as pseudo-slots. The recursion depth is bounded:
    a candidate, or a recursion entered with an arbitrary argument, may run
    forever."""
    def go(xs, timeout):
        text = "".join(" ".join(f"{k}={v}" for k, v in a.items()) + "\n" for a in xs)
        r = subprocess.run([MCVERIFY, "eval", d, fn], input=text, capture_output=True,
                           text=True, timeout=timeout, env=dict(os.environ, MCF_EVAL_DEPTH="2000"))
        if r.returncode != 0:
            raise RuntimeError(r.stdout + r.stderr)
        out = []
        for line in r.stdout.splitlines():
            slots_s, eff_s, lists_s = line.split("\t")
            res: dict = {k: int(v) for k, v in
                         (kv.split("=", 1) for kv in slots_s.split(" ") if kv)}
            res.update(kv.split("=", 1) for kv in lists_s.split(" ") if kv)
            effects = eff_s.split("\x1f") if eff_s else []
            out.append(None if diff_sim.DEPTH_MARKER in effects else (res, effects))
        return out
    try:
        return go(assigns, 20)
    except subprocess.TimeoutExpired:
        pass
    out, deadline = [], time.time() + 40
    for a in assigns:
        try:
            out += go([a], 2) if time.time() < deadline else [None]
        except subprocess.TimeoutExpired:
            out.append(None)
    return out


def overlay_dir(refdir: str, canddir: str) -> str:
    """Materialize CANDDIR-over-REFDIR for concrete evaluation."""
    tmp = tempfile.mkdtemp(prefix="mcequiv_", dir=WORK)
    for src in (refdir, canddir):
        for f in os.listdir(src):
            if f.endswith(".mcfunction"):
                with open(os.path.join(src, f)) as i, open(os.path.join(tmp, f), "w") as o:
                    o.write(i.read())
    return tmp


def initial(k: str, assign: dict) -> int:
    """Value a slot holds before execution (mirrors mcverify's initSc)."""
    return assign.get(k, 256 if k == "$c256" else 0)


def confirm(refdir: str, canddir: str, fn: str, assigns: list, hidden: set):
    """The first of `assigns` on which the two sides differ, with the
    differences, or None. A slot only one side mentions keeps its initial
    value on the other; `hidden` = the slots that may differ (`mcverify gen`
    prints them). A run that does not finish is no witness."""
    tmp = overlay_dir(refdir, canddir)
    try:
        sides = [run_evals(d, fn, assigns) for d in (refdir, tmp)]
    finally:
        shutil.rmtree(tmp, ignore_errors=True)
    for assign, r, c in zip(assigns, *sides):
        if r is None or c is None:
            continue
        (rs, re_), (cs, ce) = r, c
        diffs = {}
        for k in sorted(set(rs) | set(cs)):
            if k in hidden:
                continue
            if diff_sim.is_root(k):
                a, b = (diff_sim.parse_lean_list(x.get(k, assign.get(k, "[]")))
                        for x in (rs, cs))
            else:
                a, b = rs.get(k, initial(k, assign)), cs.get(k, initial(k, assign))
            if a != b:
                diffs[k] = {"ref": a, "cand": b}
        if re_ != ce:
            diffs["<effects>"] = {"ref": re_, "cand": ce}
        if diffs:
            return assign, diffs
    return None


def list_roots(d: str, fn: str) -> list[str]:
    """Storage-list root tokens (`@sid/name`) of FN's slot table."""
    r = subprocess.run([MCVERIFY, "slots", d, fn], capture_output=True, text=True)
    if r.returncode != 0:
        return []
    return [t for t in r.stdout.split()
            if t.startswith("@") and "." not in t.split("/", 1)[1]]


def list_fields(dirs: list[str]) -> dict:
    """root token -> fields the code accesses on its elements."""
    out: dict = {}
    pat = re.compile(r"storage (\S+) (\w+)\[[^\]]*\]\.(\w+)")
    for d in dirs:
        for f in os.listdir(d):
            if f.endswith(".mcfunction"):
                for sid, name, fld in pat.findall(open(os.path.join(d, f)).read()):
                    out.setdefault(f"@{sid}/{name}", set()).add(fld)
    return {k: sorted(v) for k, v in out.items()}


def witness(refdir: str, canddir: str, fn: str, names: list, assign: dict,
            hidden: set, trials: int = 400):
    """A state on which the two sides differ: `assign` (the scores of a
    `bv_decide` counterexample; it does not fix the initial lists, which are
    uninterpreted), else random states, half of them with those scores."""
    tmp = overlay_dir(refdir, canddir)
    try:
        roots = sorted(set(list_roots(refdir, fn)) | set(list_roots(tmp, fn)))
    finally:
        shutil.rmtree(tmp, ignore_errors=True)
    fields = list_fields([refdir, canddir])
    rng = random.Random(0)
    states = [dict(assign)]
    for i in range(trials):
        a = diff_sim.random_state(rng, names, roots, fields, small=i % 3 == 0)
        if i % 2:
            a.update(assign)
        a.update({r: diff_sim.snbt(a[r]) for r in roots})
        states.append(a)
    return confirm(refdir, canddir, fn, states, hidden)


_CALL = re.compile(r"function mcaml:([\w/.-]+)")
_MACRO_CALL = re.compile(r"function mcaml:([\w/.-]+)\$\(")
CACHE = os.path.join(HERE, ".cache")


def _read(d: str, name: str) -> bytes | None:
    p = os.path.join(d, name + ".mcfunction")
    if os.path.isfile(p):
        with open(p, "rb") as f:
            return f.read()
    return None


def reachable(dirs: list[str], fn: str) -> dict[str, bytes | None]:
    """Every file `fn` reaches through `function mcaml:...` (calls, macro
    calls and scheduled functions alike: a superset of what the checker
    reads), resolved through `dirs` (first hit wins: overlay order)."""
    out: dict[str, bytes | None] = {}
    todo = [fn]
    while todo:
        f = todo.pop()
        if f in out:
            continue
        b = next((x for x in (_read(d, f) for d in dirs) if x is not None), None)
        out[f] = b
        if b is not None:
            text = b.decode("utf-8", "replace")
            todo.extend(_CALL.findall(text))
            # `function mcaml:apply_dispatch_$(code)`: any file so named.
            for base in _MACRO_CALL.findall(text):
                for d in dirs:
                    where, stem = os.path.split(os.path.join(d, base))
                    if stem and os.path.isdir(where):
                        todo.extend(
                            os.path.relpath(os.path.join(where, n), d)[:-11]
                            for n in sorted(os.listdir(where))
                            if n.startswith(stem) and n.endswith(".mcfunction"))
    return out


def _checker_version() -> str:
    """Hash of the checker's own sources: a cached verdict is only reused by
    the checker that produced it."""
    h = hashlib.sha256()
    for root, dirs, files in os.walk(HERE):
        dirs[:] = sorted(x for x in dirs
                         if x not in (".lake", "work", ".cache", "cases", "tests", ".mcserver"))
        for f in sorted(files):
            if f.endswith((".lean", ".py")) or f == "lean-toolchain":
                with open(os.path.join(root, f), "rb") as fh:
                    h.update(os.path.relpath(os.path.join(root, f), HERE).encode()
                             + b"\0" + fh.read() + b"\0")
    with open(os.path.join(os.path.dirname(HERE), "sim", "sim.py"), "rb") as fh:
        h.update(fh.read())  # the cost model
    return h.hexdigest()


def cost_gate(refdir: str, canddir: str, fn: str, r: dict, trials: int = 60, extra: int = 0) -> dict:
    """Turn a `proved` verdict into `costlier` if the candidate charges more
    commands than the reference on some sampled input (more than `extra` more:
    the price of a test in front of a shortcut), or in all. Runs that do not
    finish (endless loops) are compared up to a call both make in the same
    state (endless.py). `unmeasured` if no input could be compared."""
    if r["verdict"] != "proved" or r.get("identical"):
        return r
    import endless  # (imports this module)
    tmp = overlay_dir(refdir, canddir)
    try:
        tabs = [diff_sim.table(d, fn)[0] for d in (refdir, tmp)]
        names = sorted(set(tabs[0][0]) | set(tabs[1][0]))
        roots = sorted(set(tabs[0][1]) | set(tabs[1][1]))
        fields = list_fields([refdir, tmp])
        rng = random.Random(0)
        total = [0, 0]
        n = loops = 0
        worst = None
        for i in range(trials):
            pick = [lambda: rng.randint(-3, 12), lambda: rng.choice(diff_sim.EDGE),
                    lambda: rng.randint(-2**31, 2**31 - 1)][i % 3]
            t = {k: pick() for k in names if k != "$c256" and k not in diff_sim.RESULT}
            for root in roots:
                fs = fields.get(root)
                t[root] = [{f: rng.randint(-1, 4) for f in fs} if fs else rng.randint(-9, 9)
                           for _ in range(rng.randint(0, 8))]
            ref = diff_sim.sim_run(refdir, fn, names, roots, t, 100_000)
            if isinstance(ref, tuple):
                continue
            if ref is None:  # the reference does not finish
                c = endless.loop_cost(refdir, tmp, fn, names, roots, t) if loops < 10 else None
                if c is None:
                    continue
                loops += 1
            else:
                w = diff_sim.sim_run(tmp, fn, names, roots, t, 100_000)
                c = [ref.chain_count,
                     100_000 if w is None or isinstance(w, tuple) else w.chain_count]
            n += 1
            total = [total[0] + c[0], total[1] + c[1]]
            if c[1] > c[0] and (worst is None or c[1] - c[0] > worst["cand"] - worst["ref"]):
                worst = {"ref": c[0], "cand": c[1],
                         "inputs": {k: v for k, v in t.items() if not k.startswith("$r")}}
    finally:
        shutil.rmtree(tmp, ignore_errors=True)
    r = dict(r, cost={"trials": n, "ref_total": total[0], "cand_total": total[1]})
    if loops:
        r["cost"]["endless"] = loops
    if not n:
        r["verdict"] = "unmeasured"
    if worst:
        r["cost"]["worst"] = worst
        if worst["cand"] - worst["ref"] > extra or total[1] > total[0]:
            r["verdict"] = "costlier"
    return r


def check(refdir: str, canddir: str, fn: str, budget: int = 10, keep: bool = False,
          wall: int = 600, shortcuts: bool = False) -> dict:
    """`check_lean`, plus (with `shortcuts`) two ways to skip Lean: a
    candidate that changes no file `fn` reaches is `proved` as is, and a
    `proved`/`refuted` verdict is reused for the same checker and the same
    reachable files. Off by default: the case suite and the self-check
    exist to exercise the checker."""
    if not shortcuts:
        return check_lean(refdir, canddir, fn, budget, keep, wall)
    ref = reachable([refdir], fn)
    cand = reachable([canddir, refdir], fn)
    if ref == cand and ref.get(fn) is not None:
        return {"verdict": "proved", "identical": True, "seconds": 0.0}
    h = hashlib.sha256(_checker_version().encode() + b"\0" + fn.encode())
    for tag, files in ((b"ref", ref), (b"cand", cand)):
        for name in sorted(files):
            b = files[name]
            h.update(tag + b"\0" + name.encode() + b"\0" +
                     (b"-" if b is None else str(len(b)).encode() + b":" + b) + b"\0")
    path = os.path.join(CACHE, h.hexdigest() + ".json")
    if os.path.isfile(path):
        with open(path) as f:
            r = json.load(f)
        r["cached"] = True
        return r
    r = check_lean(refdir, canddir, fn, budget, keep, wall)
    if r["verdict"] in ("proved", "refuted"):
        os.makedirs(CACHE, exist_ok=True)
        fd, tmp = tempfile.mkstemp(suffix=".tmp", dir=CACHE)
        with os.fdopen(fd, "w") as f:
            json.dump({k: v for k, v in r.items() if k != "file"}, f)
        os.replace(tmp, path)
    return r


def has_hints(canddir: str) -> bool:
    """Whether a candidate directory has `#!` lines or `.sum` files."""
    for f in os.listdir(canddir):
        if f.endswith(".sum"):
            return True
        if f.endswith(".mcfunction"):
            with open(os.path.join(canddir, f), encoding="utf-8") as h:
                if any(l.lstrip().startswith("#! ") for l in h):
                    return True
    return False


def check_lean(refdir: str, canddir: str, fn: str, budget: int = 10, keep: bool = False,
               wall: int = 600) -> dict:
    """Up to four attempts, each a complete proof attempt of the same theorem:
    modular (calls to functions whose file is the same on both sides stay
    opaque, see Parse.resolvePair), which needs the two states to be equal at
    each such call, then with every non-recursive call inlined; and each of
    these first with recursive bodies ending in equal states, then with their
    dead slots free (Mcf/Dead.lean). Stops at a timeout or a concretely
    confirmed refutation."""
    first = None
    for inline in (False, True):
        # A rewrite with hints is about functions that differ in registers.
        for dead in ((True, False) if has_hints(canddir) else (False, True)):
            if first and (inline and not first["opaque_calls"] or dead and not first["dead_slots"]):
                continue
            # The random part of the witness search does not depend on the mode.
            r = check_mode(refdir, canddir, fn, budget, keep, wall, inline, dead,
                           trials=0 if first else 400)
            if first and r["verdict"] == "unsupported":
                continue  # (a cycle of helpers only)
            r["mode"] = ("inline" if inline else "modular") + ("+dead" if dead else "")
            if r["verdict"] in ("proved", "refuted", "timeout", "unsupported"):
                return r
            first = first or r
    return r if "mode" in r else first


def check_mode(refdir: str, canddir: str, fn: str, budget: int, keep: bool,
               wall: int, inline: bool, dead: bool, trials: int = 400) -> dict:
    os.makedirs(WORK, exist_ok=True)
    # A name of its own: two threads sharing a file would share its verdict.
    fd, out = tempfile.mkstemp(prefix=f"{fn}_", suffix=".lean", dir=WORK)
    os.close(fd)
    env = dict(os.environ, MCF_INLINE="1" if inline else "0",
               MCF_DEAD="1" if dead else "0")
    g = subprocess.run([MCVERIFY, "gen", refdir, canddir, fn, out, str(budget)],
                       capture_output=True, text=True, env=env)
    m = re.search(r"^opaque-calls: (\d+)$", g.stderr, re.M)
    opaque = int(m.group(1)) if m else 0
    m = re.search(r"^dead-slots: (\d+)$", g.stderr, re.M)
    freed = int(m.group(1)) if m else 0
    m = re.search(r"^unobserved: (.*)$", g.stderr, re.M)
    hidden = set(m.group(1).split()) if m else set()
    res = _check_gen(refdir, canddir, fn, budget, keep, wall, out, g, hidden, trials)
    if os.path.exists(out) and os.path.getsize(out) == 0:  # nothing to prove
        os.unlink(out)
    res["opaque_calls"] = opaque
    res["dead_slots"] = freed
    return res


# What a finished proof may rest on: Lean's three standard axioms and the
# results of `native_decide` / `bv_decide`'s compiled checks.
AXIOMS = re.compile(r"propext|Classical\.choice|Quot\.sound|Lean\.(ofReduceBool|trustCompiler)|"
                    r"[\w.]*\._native\.[\w.]*ax\w*")


def axioms_ok(text: str) -> bool:
    """The file's last command is `#print axioms verified`: its output shows
    that the theorem exists and depends on nothing else (`sorryAx`)."""
    m = re.search(r"'verified' depends on axioms: \[([^\]]*)\]", text)
    return bool(m) and all(AXIOMS.fullmatch(a.strip()) for a in m.group(1).split(","))


def _check_gen(refdir, canddir, fn, budget, keep, wall, out, g, hidden, trials=400) -> dict:
    if g.returncode == 3:
        return {"verdict": "unsupported", "reason": g.stdout.strip()[len("UNSUPPORTED: "):]}
    if g.returncode not in (0, 4, 5):
        return {"verdict": "error", "reason": (g.stdout + g.stderr).strip()}
    names = g.stdout.splitlines()
    if g.returncode in (4, 5):
        # No theorem to try: the effect sequences differ, or a side condition
        # fails. A concrete witness still makes it a real refutation.
        why = names[0]
        names = names[1:]
        w = witness(refdir, canddir, fn, names, {}, hidden, trials)
        if w:
            return {"verdict": "refuted", "inputs": w[0], "diffs": w[1],
                    "reason": "effect sequences differ" if g.returncode == 4 else why}
        if g.returncode == 5:
            return {"verdict": "unsafe", "reason": why[len("UNSAFE: "):]}
        return {"verdict": "effects_mismatch",
                "reason": "effect sequences differ structurally; no concrete witness"}
    t0 = time.time()
    lr = run_lean(out, wall)
    if lr is None:
        return {"verdict": "timeout", "reason": f"wall clock {wall}s", "file": out}
    rc, text = lr
    secs = round(time.time() - t0, 2)
    res = {"seconds": secs, "slots": len(names)}
    if keep:
        res["file"] = out
    errors = [l for l in text.splitlines() if ": error" in l]
    if rc == 0 and not errors and axioms_ok(text):
        res["verdict"] = "proved"
        if not keep:
            os.unlink(out)
        return res
    res["file"] = out
    if "timed out" in text:
        res["verdict"] = "timeout"
        return res
    # A goal without variables ("3 = 4") has no hypotheses for bv_decide.
    if "counterexample" in text or "None of the hypotheses are in the supported" in text:
        assign = {}
        for m in re.finditer(r"^sc\S* (\d+) = (\d+)#32$", text, re.M):
            k = int(m.group(1))
            if k < len(names):
                assign[names[k]] = signed(int(m.group(2)))
        for n in diff_sim.RESULT:
            assign.pop(n, None)
        for n in names:  # runtime constants hold their value
            if n == "$c256":
                assign[n] = 256
        w = witness(refdir, canddir, fn, names, assign, hidden, trials)
        if w:
            res.update(verdict="refuted", inputs=w[0], diffs=w[1])
        else:
            res.update(verdict="unconfirmed", inputs=assign, diffs={})
        return res
    if rc == 137 or rc < 0:
        res.update(verdict="timeout", reason=f"lean killed (rc={rc}, likely memory)")
        return res
    res.update(verdict="error", reason="\n".join(errors[:5]) or text[-2000:])
    return res


def run_cases(names: list[str]) -> int:
    root = os.path.join(HERE, "cases")
    bad = 0
    for name in sorted(os.listdir(root)):
        if names and name not in names:
            continue
        d = os.path.join(root, name)
        spec = json.load(open(os.path.join(d, "case.json")))
        r = check(os.path.join(d, "ref"), os.path.join(d, "cand"), spec["fn"],
                  spec.get("budget", 10))
        if spec.get("cost", True):
            r = cost_gate(os.path.join(d, "ref"), os.path.join(d, "cand"), spec["fn"], r)
        # `not_proved`: Lean must reject it, whatever is known beyond that (a
        # wrong rewrite of an endless loop has no run to refute it with).
        ok = (r["verdict"] in ("refuted", "unconfirmed", "timeout")
              if spec["expect"] == "not_proved" else r["verdict"] == spec["expect"])
        bad += not ok
        extra = ""
        if r["verdict"] in ("refuted", "unconfirmed"):
            extra = f" inputs={r['inputs']} diffs={r['diffs']}"
        elif r["verdict"] == "costlier":
            extra = f" {r['cost']['worst']}"
        elif r["verdict"] in ("unsupported", "error", "unsafe"):
            extra = f" ({r.get('reason','')[:160]})"
        print(f"{'PASS' if ok else 'FAIL'} {name}: {r['verdict']}"
              f" (expected {spec['expect']}, {r.get('seconds','-')}s, {r.get('mode','-')}){extra}", flush=True)
    return 1 if bad else 0


def main(argv: list[str]) -> int:
    if len(argv) >= 4 and argv[0] == "check":
        budget = 10
        if "--budget" in argv:
            budget = int(argv[argv.index("--budget") + 1])
        r = check(argv[1], argv[2], argv[3], budget, keep="--keep" in argv,
                  shortcuts="--no-cache" not in argv)
        if "--no-cost" not in argv:
            r = cost_gate(argv[1], argv[2], argv[3], r)
        print(json.dumps(r, indent=2))
        return {"proved": 0, "refuted": 1}.get(r["verdict"], 2)
    if argv and argv[0] == "cases":
        return run_cases(argv[1:])
    print(__doc__)
    return 2


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
