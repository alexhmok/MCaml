#!/usr/bin/env python3
"""Check for scripts/tests/test_closures_in_data.mcaml: functions stored in
records, tuples, constructors and lists.

Every `let t_NAME () : .. (* N *)` in the source must return N, after any
paused run has been resumed. Also checks the compiler's closure report on
small programs: a stored lambda is reported as dispatched, and
MCAML_STRICT_HOT=1 rejects such a call in a hot loop.

    ./mcaml -o build_clodata < scripts/tests/test_closures_in_data.mcaml
    python3 tools/sim_check_closures_in_data.py build_clodata
"""
import os
import re
import subprocess
import sys
import tempfile

REPO = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
sys.path.insert(0, os.path.join(REPO, "sim"))
import sim  # noqa: E402

SOURCE = os.path.join(REPO, "scripts", "tests", "test_closures_in_data.mcaml")

HOT = """type b = { act : int -> int }
let f () : int =
  let s = ref 0 in
  let b = { act = fun (x : int) -> x * x } in
  for i = 0 to 40 do s := !s + b.act i done;
  !s
"""


def call(fn: str):
    """$ret after the run and everything it scheduled; and the tick count."""
    w = sim.World()
    sim.run_function(w, fn)
    ticks = 0
    while w.scheduled and ticks < 10_000:
        todo, w.scheduled = w.scheduled, []
        for t in dict.fromkeys(todo):
            sim.run_function(w, t)
        ticks += 1
    if w.chain_aborts:
        return "chain limit", ticks
    return w.scores.get("$ret"), ticks


def compile_hot(**env: str):
    # The report comes from closure specialization, whatever this build is.
    base = {k: v for k, v in os.environ.items()
            if k not in ("MCAML_O0", "MCAML_NO_CLOSURE_SPEC")}
    with tempfile.TemporaryDirectory() as out:
        return subprocess.run(
            [os.path.join(REPO, "mcaml"), "-o", out], input=HOT, text=True,
            capture_output=True, env={**base, **env})


def dispatch_case(calls: int, stored: bool) -> str:
    """`calls` calls of x + k + 1, direct or through a ref; the lambdas of
    a0..a2 come first in the dispatcher."""
    src = "let g (x : int) (k : int) : int = x + k + 1\n"
    for i in range(3 if stored else 0):
        src += (f"let a{i} (z : int) : (int -> int) list = "
                f"[fun (x : int) -> x + z + {i}]\n")
    body = "let v0 = n in "
    if stored:
        body += "let r = ref (fun (x : int) -> x + k + 1) in let h = !r in "
    for i in range(calls):
        body += f"let v{i + 1} = {f'h v{i}' if stored else f'g v{i} k'} in "
    return src + f"let f (n : int) (k : int) : int = {body}v{calls}\n"


def one_call_cost(stored: bool):
    """Chain cost of one more call, and the compiler's figure for it."""
    cost, note = [], None
    env = {k: v for k, v in os.environ.items() if not k.startswith("MCAML_")}
    env.update(MCAML_NO_INLINE="1", MCAML_NO_INLINE2="1")
    for calls in (2, 3):
        with tempfile.TemporaryDirectory() as out:
            r = subprocess.run(
                [os.path.join(REPO, "mcaml"), "-o", out], text=True,
                input=dispatch_case(calls, stored), capture_output=True, env=env)
            saved, sim.DIR = sim.DIR, out
            w = sim.World()
            w.scores.update(param_0=5, param_1=2)
            sim.run_function(w, "f")
            sim.DIR = saved
        assert w.scores["$ret"] == 5 + 3 * calls
        cost.append(w.chain_count)
        m = re.search(r"f__lam\d+: ESCAPING via stored in a ref — (\d+) more",
                      r.stderr)
        note = int(m.group(1)) if m else None
    return cost[1] - cost[0], note


def main() -> int:
    build_dir = sys.argv[1] if len(sys.argv) > 1 else "build_clodata"
    sim.DIR = os.path.abspath(build_dir)
    sys.setrecursionlimit(20000)
    bad = 0

    def check(what: str, got, want) -> None:
        nonlocal bad
        if got != want:
            print(f"FAIL: {what} = {got} (want {want})")
            bad += 1

    with open(SOURCE, encoding="utf-8") as f:
        text = f.read()
    wanted = re.findall(r"^let (t_\w+) \(\)[^\n]*?\(\* (-?\d+) \*\)$", text, re.M)
    declared = re.findall(r"^let (t_\w+)", text, re.M)
    assert [n for n, _ in wanted] == declared, "an entry has no expected value"
    # The old tick guard does not promise $ret after a pause.
    legacy = os.environ.get("MCAML_YIELD_UNWIND") == "0"
    for name, want in wanted:
        got, ticks = call(name)
        if name == "t_pause":
            if legacy:
                continue
            check("t_pause pauses", ticks > 0, True)
        check(name, got, int(want))

    r = compile_hot(MCAML_STRICT_HOT="0")
    check("compile", r.returncode, 0)
    check("report", "ESCAPING via stored in a data structure" in r.stderr, True)
    r = compile_hot(MCAML_STRICT_HOT="1")
    check("strict exit", r.returncode != 0, True)
    check("strict message", "inside hot loop" in r.stderr, True)

    direct, _ = one_call_cost(False)
    dispatched, reported = one_call_cost(True)
    check("reported dispatch cost", reported, dispatched - direct)

    print(f"CLOSURES IN DATA {'FAILED' if bad else 'PASSED'} "
          f"({len(wanted)} functions, report, dispatch cost, strict mode)")
    return 1 if bad else 0


if __name__ == "__main__":
    sys.exit(main())
