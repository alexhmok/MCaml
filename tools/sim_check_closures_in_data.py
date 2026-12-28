#!/usr/bin/env python3
"""Check for scripts/tests/test_closures_in_data.mcaml: functions stored in
records, tuples, constructors and lists.

Every `fun t_NAME(): .. (* N *)` in the source must return N, after any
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
fun f(): int =
  let s = ref 0 in
  let b = { act = fun (x: int) -> x * x } in
  for i = 0 to 40 do s := !s + b.act(i) done;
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
    wanted = re.findall(r"^fun (t_\w+)\(\)[^\n]*?\(\* (-?\d+) \*\)$", text, re.M)
    declared = re.findall(r"^fun (t_\w+)\(", text, re.M)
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

    print(f"CLOSURES IN DATA {'FAILED' if bad else 'PASSED'} "
          f"({len(wanted)} functions, report, strict mode)")
    return 1 if bad else 0


if __name__ == "__main__":
    sys.exit(main())
