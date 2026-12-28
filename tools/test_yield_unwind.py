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


def poly(x):
    a = i32(x * 3 + 1); b = i32(a * a - x); c = i32(b * 2 + a)
    d = i32(c - b + x * x); e = i32(d * 3 - a); f = i32(e + b * 2 - c)
    g = i32(f * f) % 10007; h = i32(g + d - e); i_ = i32(h * 5 + a - b)
    j = i_ % 9973 + g; k = i32(j * j) % 10009 - h; l = i32(k + i_ * 2 - j)
    m = i32(l * 7) % 99991 + k; o = i32(m - l + a * 2)
    return i32(o + j * 3)


def poly_user(n):
    return i32(poly(n) * 2 + poly(n + 1) - poly(n % 7))


def fib(n):
    a, b = 0, 1
    for _ in range(n):
        a, b = b, a + b
    return a


def ack(m, n):
    import sys as _s
    _s.setrecursionlimit(100000)
    if m == 0:
        return n + 1
    if n == 0:
        return ack(m - 1, 1)
    return ack(m - 1, ack(m, n - 1))


def clo_rec(n, k):
    if n <= 0:
        return k
    r = (clo_rec(n - 1, k) + n if n % 3 == 0
         else i32(clo_rec(n - 1, k + 1) * 3) % 1009 + k)
    return i32(r + n)


def clo_user(n):
    return i32(clo_rec(n, 2) * 1000 + clo_rec(n // 2, 5) - n)


def clo_loop(n):
    f = ((lambda x: sum_loop(1, x + n, 0)) if n % 2 == 0
         else (lambda x: sum_loop(1, x, 0) - n))
    return i32(f(n) + f(3) * 2)


CASES = [
    ("wrapper", (1000,), lambda n: i32(sum_loop(1, n, 0) * 2 + 1)),
    ("wrapper", (50000,), lambda n: i32(sum_loop(1, n, 0) * 2 + 1)),
    ("lvl1", (400,), lvl1),
    ("nested", (30, 40), nested),
    ("forloops", (30, 30), forloops),
    ("hof", (300,), hof),
    ("branchy", (120,), branchy),
    ("branchy", (31,), branchy),
    ("poly_user", (12345,), poly_user),
    ("poly_user", (-77,), poly_user),
    ("fib_user", (18,), lambda n: i32(fib(n) * 3 + 1)),
    ("ack_lite", (2, 40), ack),
    ("parity", (5001,), lambda n: 2 if n % 2 == 0 else 1),
    ("parity", (5000,), lambda n: 2 if n % 2 == 0 else 1),
    # Through the apply dispatcher (closures the compiler can't resolve).
    # clo_rec's only cycle goes through it: without a checkpoint there,
    # clo_rec(200, 1) ran 19,900 commands in one tick.
    ("clo_rec", (200, 1), clo_rec),
    ("clo_user", (150,), clo_user),
    ("clo_loop", (200,), clo_loop),
    ("clo_loop", (201,), clo_loop),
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


def check_build(work, split, fails):
    """Compile with the tiny budget (and, if [split], a tiny tick_split
    threshold so nearly every function is cut into chunks), then run
    every case."""
    env = {k: v for k, v in os.environ.items()
           if not k.startswith(("MCAML_LOOP_ITER_LIMIT", "MCAML_NO_TICK",
                                "MCAML_TICK_BUDGET"))}
    env.update(MCAML_YIELD_UNWIND="1", MCAML_TICK_COMMANDS=str(BUDGET))
    if split:
        env["MCAML_TICK_BUDGET"] = str(split)
    r = subprocess.run([os.path.join(REPO, "mcaml"),
                        "scripts/tests/test_yield_unwind.mcaml", "-o", work],
                       cwd=REPO, env=env, capture_output=True, text=True)
    if r.returncode != 0:
        print(r.stderr)
        fails.append(f"compile failed (split {split})")
        return
    label = f" [cuts every {split}]" if split else ""
    for fn, args, ref in CASES:
        want = ref(*args)
        w, ticks, maxc = run(work, fn, args)
        got = w.scores.get("$ret")
        tag = f"{fn}{args}{label}"
        n0 = len(fails)
        if got != want:
            fails.append(f"{tag}: $ret={got}, want {want}")
        # Straight-line poly_user only pauses when it is cut.
        if ticks < 2 and (split or fn != "poly_user"):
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
        if len(fails) == n0:
            print(f"  ok {tag}: $ret={got} in {ticks} ticks, "
                  f"max {maxc} commands/tick")
    fails += busy_case(work)


def chain_limit_case(fails):
    """--chain-limit drives the scheduler: at 328 the two budgets are
    300 and 250 (60000/65536 and 50000/65536 of it), so the build equals
    one with those budgets given explicitly, and differs from default."""
    base = {k: v for k, v in os.environ.items()
            if not k.startswith(("MCAML_LOOP_ITER_LIMIT", "MCAML_NO_TICK",
                                 "MCAML_TICK_", "MCAML_CHAIN_LIMIT"))}
    base["MCAML_YIELD_UNWIND"] = "1"

    def build(args, env):
        with tempfile.TemporaryDirectory(prefix="mcaml_yu_") as d:
            subprocess.run([os.path.join(REPO, "mcaml"), *args,
                            "scripts/tests/test_yield_unwind.mcaml", "-o", d],
                           cwd=REPO, env={**base, **env}, check=True,
                           capture_output=True)
            out = {}
            for root, _, names in os.walk(d):
                for n in names:
                    f = os.path.join(root, n)
                    with open(f, "rb") as h:
                        out[os.path.relpath(f, d)] = h.read()
            return out

    limited = build(["--chain-limit", "328"], {})
    if limited != build([], {"MCAML_TICK_COMMANDS": "300",
                             "MCAML_TICK_BUDGET": "250"}):
        fails.append("--chain-limit 328 differs from budgets 300/250")
    elif limited == build([], {}):
        fails.append("--chain-limit 328 changed nothing")
    else:
        print("  ok --chain-limit 328 gives budgets 300/250")


def main() -> int:
    fails = []
    chain_limit_case(fails)
    # Second build: tick_split cuts as checkpoints. Before them a cut
    # returned one level: poly_user(12345) gave -1696015386, not 895469709.
    for split in (None, 4):
        work = tempfile.mkdtemp(prefix="mcaml_yu_")
        try:
            check_build(work, split, fails)
        finally:
            shutil.rmtree(work, ignore_errors=True)
    for f in fails:
        print(f"FAIL yield-unwind: {f}")
    print("PASS yield-unwind resume" if not fails
          else "FAIL yield-unwind resume")
    return 1 if fails else 0


if __name__ == "__main__":
    sys.exit(main())
