#!/usr/bin/env python3
"""MCAML_YIELD_UNWIND=1 regression check (run from verify_canary.py).

Compiles scripts/tests/test_yield_unwind.mcaml with the unwinding
scheduler and a tiny budget (MCAML_TICK_COMMANDS=300), so nearly every
loop pauses, at every call depth, then runs each entry point in sim.py
replaying `schedule … 1t` as later ticks (the real scheduler runs
`__resume`), and requires:

  * the final $ret equals a Python reference (int32 wrap included);
  * the run really paused (more than one tick), so the check exercises
    unwind + resume rather than a synchronous finish;
  * no tick ran more than MAX_TICK_FACTOR x the budget (the bound is
    the budget times the cost model's underestimate of vanilla's chain
    cost, ~1.6-1.8x today; tick_guard has no bound for nested loops);
  * every resume record was consumed (mcaml:sched U and R empty) and
    the save/restore frame stack is balanced (mcaml:stk frames empty).

    python3 tools/test_yield_unwind.py
"""
import os
import shutil
import subprocess
import sys
import tempfile

REPO = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
sys.path.insert(0, os.path.join(REPO, "sim"))
import sim  # noqa: E402

BUDGET = 300
MAX_TICK_FACTOR = 3


def i32(v):
    return (v + 2**31) % 2**32 - 2**31


def sum_loop(i, n, acc):
    return acc + sum(range(i, n + 1)) if i <= n else acc


def lvl3(n): return i32(sum_loop(1, n, 0) + 7)
def lvl2(n): return i32(n * 3 + lvl3(n))
def floordiv(a, b): return a // b


def lvl1(n):
    return i32((n + 100) * 1000 + lvl2(n) - lvl2(floordiv(n, 2)))


def inner(j, m, acc): return acc + sum(x * x for x in range(j, m))


def nested(n, m):
    return i32(sum(inner(0, m, 0) + i for i in range(n)) + 1)


def forloops(n, m):
    return i32(sum(i * j + 1 for i in range(n) for j in range(m)))


def hof(n):
    f = lambda k: sum_loop(1, n + k, 0)
    return i32(f(f(3) % 1000) + 5)


def branchy(n):
    x = sum_loop(1, n, 0) if n > 50 else inner(0, n, 0)
    y = lvl3(n) if n % 2 == 0 else -lvl3(n)
    return i32(x - y)


CASES = [
    ("wrapper", (1000,), lambda n: i32(sum_loop(1, n, 0) * 2 + 1)),
    ("wrapper", (50000,), lambda n: i32(sum_loop(1, n, 0) * 2 + 1)),
    ("lvl1", (400,), lvl1),
    ("nested", (30, 40), nested),
    ("forloops", (30, 30), forloops),
    ("hof", (300,), hof),
    ("branchy", (120,), branchy),
    ("branchy", (31,), branchy),
]


def run(build, fn, args):
    sim.DIR = build
    w = sim.World()
    for i, a in enumerate(args):
        w.scores[f"param_{i}"] = a
    w.scheduled.clear()
    sim.run_function(w, fn)
    ticks, maxc = 1, w.chain_count
    while w.scheduled and ticks < 100000:
        todo, w.scheduled = w.scheduled, []
        for f in dict.fromkeys(todo):         # `schedule … 1t` replaces
            sim.run_function(w, f)
            maxc = max(maxc, w.chain_count)
        ticks += 1
    return w, ticks, maxc


def busy_case(build):
    """One task at a time. While wrapper(1000) is paused, a player sets
    param_0 and calls another entry point: the call is refused (busy
    message, `return fail`), the paused run still finishes with the
    right result (its loop's parameters came back from its resume
    record, not from the overwritten param_0), $busy reads 1 while it is
    paused and 0 once $ret is final, and entry points work again."""
    out = []
    sim.DIR = build
    w = sim.World()
    w.scores["param_0"] = 1000
    w.scheduled.clear()
    sim.run_function(w, "wrapper")
    if not w.scheduled or w.scores.get("$busy") != 1:
        return ["busy: wrapper(1000) did not pause with $busy = 1"]
    w.scores["param_0"] = 999999          # a player preparing another call
    w.scores["param_1"] = 7
    w.scores["$ret"] = -42
    viz0 = len(w.viz)
    sim.run_function(w, "lvl1")
    if w.scores.get("$ret") != -42:
        out.append(f"busy: refused call changed $ret to {w.scores.get('$ret')}")
    if not any("busy" in str(v) for v in w.viz[viz0:]):
        out.append("busy: refused call printed no busy message")
    ticks = 1
    while w.scheduled and ticks < 100000:
        todo, w.scheduled = w.scheduled, []
        for f in dict.fromkeys(todo):
            sim.run_function(w, f)
        ticks += 1
        if w.scheduled and w.scores.get("$busy") != 1:
            out.append("busy: $busy dropped to 0 while still paused")
            break
    want = i32(sum_loop(1, 1000, 0) * 2 + 1)
    if w.scores.get("$ret") != want:
        out.append(f"busy: wrapper(1000) = {w.scores.get('$ret')} after the "
                   f"refused call, want {want}")
    if w.scores.get("$busy") != 0:
        out.append(f"busy: $busy = {w.scores.get('$busy')} after the run")
    w.scores["param_0"] = 3
    sim.run_function(w, "lvl1")
    while w.scheduled:
        todo, w.scheduled = w.scheduled, []
        for f in dict.fromkeys(todo):
            sim.run_function(w, f)
    if w.scores.get("$ret") != lvl1(3):
        out.append(f"busy: lvl1(3) after the run = {w.scores.get('$ret')}, "
                   f"want {lvl1(3)}")
    if not out:
        print(f"  ok busy: second call refused while paused; wrapper(1000) "
              f"still {want} after {ticks} ticks; entry points work again")
    return out


def main() -> int:
    work = tempfile.mkdtemp(prefix="mcaml_yu_")
    fails = []
    try:
        env = {k: v for k, v in os.environ.items()
               if not k.startswith(("MCAML_LOOP_ITER_LIMIT", "MCAML_NO_TICK"))}
        env.update(MCAML_YIELD_UNWIND="1", MCAML_TICK_COMMANDS=str(BUDGET))
        r = subprocess.run([os.path.join(REPO, "mcaml"),
                            "scripts/tests/test_yield_unwind.mcaml", "-o", work],
                           cwd=REPO, env=env, capture_output=True, text=True)
        if r.returncode != 0:
            print(r.stderr)
            print("FAIL yield-unwind: compile failed")
            return 1
        for fn, args, ref in CASES:
            want = ref(*args)
            w, ticks, maxc = run(work, fn, args)
            got = w.scores.get("$ret")
            tag = f"{fn}{args}"
            if got != want:
                fails.append(f"{tag}: $ret={got}, want {want}")
            if ticks < 2:
                fails.append(f"{tag}: finished in one tick (no pause tested)")
            if maxc > MAX_TICK_FACTOR * BUDGET:
                fails.append(f"{tag}: a tick ran {maxc} commands "
                             f"(> {MAX_TICK_FACTOR} x budget {BUDGET})")
            st = w.storage
            left = {k: st.get(sid, {}).get(k) for sid, k in
                    (("mcaml:sched", "U"), ("mcaml:sched", "R"),
                     ("mcaml:stk", "frames"))}
            if any(v for v in left.values()):
                fails.append(f"{tag}: leftover runtime state {left}")
            if not fails:
                print(f"  ok {tag}: $ret={got} in {ticks} ticks, "
                      f"max {maxc} commands/tick")
        fails += busy_case(work)
    finally:
        shutil.rmtree(work, ignore_errors=True)
    for f in fails:
        print(f"FAIL yield-unwind: {f}")
    print("PASS yield-unwind resume" if not fails
          else "FAIL yield-unwind resume")
    return 1 if fails else 0


if __name__ == "__main__":
    sys.exit(main())
