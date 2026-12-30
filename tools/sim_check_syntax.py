#!/usr/bin/env python3
"""Check for scripts/tests/test_syntax.mcaml: guards, or-/as-patterns,
`function`, else-less if, begin/end, while, downto, record update, type
aliases, option, `@`, bitwise operators, local functions and mutually
recursive types.

Every `let t_NAME () : .. (* N *)` in the source must return N. The bitwise
functions are compared with Python on edge values and random operands.

    ./mcaml -o build_syntax < scripts/tests/test_syntax.mcaml
    python3 tools/sim_check_syntax.py build_syntax
"""
import os
import random
import re
import sys

REPO = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
sys.path.insert(0, os.path.join(REPO, "sim"))
import sim  # noqa: E402

SOURCE = os.path.join(REPO, "scripts", "tests", "test_syntax.mcaml")


def i32(n: int) -> int:
    n &= 0xFFFFFFFF
    return n - (1 << 32) if n >= 1 << 31 else n


def shift(op):
    """`a op n` for any n: a count below 1 leaves a alone."""
    return lambda a, n: a if n <= 0 else op(a, n)


SHL = shift(lambda a, n: i32(a << min(n, 32)))
SHR = shift(lambda a, n: i32((a & 0xFFFFFFFF) >> n))
SAR = shift(lambda a, n: a >> n)

UNARY = {
    "bnot": lambda a: ~a,
    "mask15": lambda a: a & 15,
    "mask_big": lambda a: a & 0x7FFFFFFF,
    "shr1": lambda a: SHR(a, 1),
    "shr4": lambda a: SHR(a, 4),
    "shr31": lambda a: SHR(a, 31),
    "sar3": lambda a: SAR(a, 3),
    "sar31": lambda a: SAR(a, 31),
    "sar40": lambda a: SAR(a, 40),
    "shl31": lambda a: SHL(a, 31),
    "shl32": lambda a: SHL(a, 32),
}
BINARY = {"band": lambda a, b: a & b, "bor": lambda a, b: a | b,
          "bxor": lambda a, b: a ^ b}
SHIFTS = {"shl": SHL, "shr": SHR, "sar": SAR}


def call(fn: str, *args: int):
    w = sim.World()
    for i, a in enumerate(args):
        w.scores[f"param_{i}"] = a
    sim.run_function(w, fn)
    if w.chain_aborts:
        return "chain limit"
    return w.scores.get("$ret")


def main() -> int:
    build_dir = sys.argv[1] if len(sys.argv) > 1 else "build_syntax"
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
    for name, want in wanted:
        check(name, call(name), int(want))

    rng = random.Random(7)
    edge = [0, 1, -1, 2, 7, -8, 2**31 - 1, -2**31, -2**31 + 1, 2**30, 0x55555555]
    vals = edge + [i32(rng.getrandbits(32)) for _ in range(12)]
    for name, f in UNARY.items():
        for a in vals:
            check(f"{name}({a})", call(name, a), f(a))
    for name, f in BINARY.items():
        for a in edge:
            for b in edge:
                check(f"{name}({a}, {b})", call(name, a, b), f(a, b))
        for _ in range(20):
            a, b = i32(rng.getrandbits(32)), i32(rng.getrandbits(32))
            check(f"{name}({a}, {b})", call(name, a, b), f(a, b))
    for name, f in SHIFTS.items():
        for a in vals:
            for n in (-3, 0, 1, 2, 15, 30, 31, 32, 40):
                check(f"{name}({a}, {n})", call(name, a, n), f(a, n))

    print(f"SYNTAX {'FAILED' if bad else 'PASSED'} ({len(wanted)} functions, "
          "bitwise operators against Python)")
    return 1 if bad else 0


if __name__ == "__main__":
    sys.exit(main())
