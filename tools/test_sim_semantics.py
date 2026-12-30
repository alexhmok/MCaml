#!/usr/bin/env python3
"""Sim-only regression test: sim.py against behaviour MEASURED on a
vanilla 26.3 server (verify/tests/sim_semantics/).

Each `t_*.mcfunction` there is one case. Its header says how many marker
entities to summon before the run (`# entities: 0,1,3`; entity i is
`summon minecraft:marker i 0 0 {Tags:["t","m<i>"]}`, both on the server
and in the sim) and, per entity count, what one top-level run did on the
server, as recorded by `verify/diff_server.py semantics --record`:

    # @3: cost=5 ents=3 scores={"$x": 3} say=["hi", "hi", "hi"]

`cost` is the maxCommandChainLength quota the run used, `ents` the
number of entities afterwards, `scores` every score except `$c256`
(absent = unset), `say` the `say` lines (speaker stripped). The other
`.mcfunction` files are helpers the cases call. Topics: entity fan-out
(`t_e_*`), storage and out-of-range array access (`t_s_*`), function
results and macro calls (`t_f_*`), strings: SNBT literals, NBT paths,
`set string` (`t_n_*`), macro substitution of values (`t_m_*`), and
text components (`t_c_*`). The last have one more field, `chat`: the text
of each `tellraw` line the case ran.

    python3 tools/test_sim_semantics.py [--sim PATH] [-v]

It also compiles verify/tests/oob_arrays.mcaml (default and MCAML_O0=1
builds) and runs its `oob_all`, which folds every out-of-range array
access form into one number; the server returned OOB_ALL for both.

`--sim` loads another sim.py (e.g. an old revision's, to show the cases
fail there). Exit 1 on any mismatch.
"""
import argparse
import contextlib
import importlib.util
import io
import json
import os
import re
import shutil
import subprocess
import sys
import tempfile

REPO = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
CASES = os.path.join(REPO, "verify", "tests", "sim_semantics")
OOB_ALL = -117732994      # oob_all() on the 26.3 server, default and O0
REC_RE = re.compile(r'^# @(\d+): cost=(\d+) ents=(\d+) scores=(\{.*?\}) say=(\[.*?\])(?: chat=(\[.*\]))?$')


def summon_line(i: int) -> str:
    return f'summon minecraft:marker {i} 0 0 {{Tags:["t","m{i}"]}}'


def load_cases(d: str = CASES) -> list[dict]:
    out = []
    for f in sorted(os.listdir(d)):
        if not (f.startswith("t_") and f.endswith(".mcfunction")):
            continue
        text = open(os.path.join(d, f)).read()
        m = re.search(r"^# entities: ([\d,]+)$", text, re.M)
        ns = [int(x) for x in m.group(1).split(",")] if m else [0]
        rec = {}
        for line in text.splitlines():
            r = REC_RE.match(line)
            if r:
                rec[int(r.group(1))] = {
                    "cost": int(r.group(2)), "ents": int(r.group(3)),
                    "scores": json.loads(r.group(4)),
                    "say": json.loads(r.group(5))}
                if r.group(6) is not None:
                    rec[int(r.group(1))]["chat"] = json.loads(r.group(6))
        out.append({"name": f[:-len(".mcfunction")], "ns": ns, "rec": rec,
                    "path": os.path.join(d, f)})
    return out


def sim_case(sim, d: str, name: str, n: int) -> dict:
    """One top-level run of case [name] with [n] markers, in [sim]."""
    sim.DIR = d
    w = sim.World(chain_limit=None)
    for i in range(n):
        sim._exec_line(w, summon_line(i), 0)
    w.viz.clear()
    with contextlib.redirect_stderr(io.StringIO()):
        sim.run_function(w, name)
    got = {"cost": w.chain_count,
           "ents": len(getattr(w, "entities", ())),
           "scores": {k: v for k, v in w.scores.items() if k != "$c256"},
           "say": list(w.say)}
    if name.startswith("t_c_"):
        got["chat"] = list(getattr(w, "chat", ()))
    return got


def main() -> int:
    ap = argparse.ArgumentParser()
    ap.add_argument("--sim", default=os.path.join(REPO, "sim", "sim.py"))
    ap.add_argument("-v", action="store_true")
    a = ap.parse_args()
    spec = importlib.util.spec_from_file_location("sim_under_test", a.sim)
    sim = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(sim)
    bad = runs = 0
    for c in load_cases():
        for n in c["ns"]:
            want = c["rec"].get(n)
            if want is None:
                print(f"UNRECORDED {c['name']}@{n} (run diff_server.py "
                      f"semantics --record)")
                bad += 1
                continue
            runs += 1
            try:
                got = sim_case(sim, CASES, c["name"], n)
            except Exception as e:  # noqa: BLE001 — a crash is a failure
                got = {"crash": f"{type(e).__name__}: {e}"}
            diff = {k: (want[k], got.get(k)) for k in want
                    if want[k] != got.get(k)}
            if "crash" in got:
                diff["crash"] = got["crash"]
            if diff:
                bad += 1
                print(f"FAIL {c['name']}@{n} (server, sim): {diff}")
            elif a.v:
                print(f"ok   {c['name']}@{n}")
    for env in ({}, {"MCAML_O0": "1"}):
        out = tempfile.mkdtemp(prefix="mcaml_oob_")
        try:
            r = subprocess.run(
                [os.path.join(REPO, "mcaml"), "verify/tests/oob_arrays.mcaml",
                 "-o", out], cwd=REPO, capture_output=True,
                env=dict(os.environ, **env))
            if r.returncode != 0:
                print(f"FAIL compiling oob_arrays.mcaml {env}: "
                      f"{r.stderr.decode()[-500:]}")
                bad += 1
                continue
            runs += 1
            sim.DIR = out
            w = sim.World()
            try:
                with contextlib.redirect_stderr(io.StringIO()):
                    sim.run_function(w, "oob_all")
                got = w.scores.get("$ret")
            except Exception as e:  # noqa: BLE001
                got = f"crash {type(e).__name__}: {e}"
            if got != OOB_ALL:
                bad += 1
                print(f"FAIL oob_arrays oob_all {env}: server {OOB_ALL}, "
                      f"sim {got}")
        finally:
            shutil.rmtree(out, ignore_errors=True)
    print(f"sim semantics: {runs} measured runs, {bad} mismatching sim.py")
    return 1 if bad else 0


if __name__ == "__main__":
    sys.exit(main())
