#!/usr/bin/env python3
"""What the verified rewrites of village.mcaml save.

  measure.py [REWRITTEN_BUILD]

Builds the program twice (ordinary; with rewrites/, or takes the build
`verify/accept.py` wrote), runs both in sim/sim.py with vanilla's command
costs and chain limit, scheduled ticks included, and prints commands and
ticks per call. Stops if a result differs.
"""
import os
import subprocess
import sys
import tempfile

HERE = os.path.dirname(os.path.abspath(__file__))
REPO = os.path.dirname(os.path.dirname(os.path.dirname(HERE)))
sys.path.insert(0, os.path.join(REPO, "sim"))
import sim  # noqa: E402

MCAML = os.environ.get("MCAML_BIN", os.path.join(REPO, "_build", "default", "src", "main.exe"))
CALLS = [("xp_for", (30, 0)), ("xp_for", (100, 0)), ("xp_for", (1000, 0)),
         ("time_of_day", (24000 * 10 + 5,)), ("time_of_day", (24000 * 365 + 5,)),
         ("time_of_day", (2000000000,)),
         ("bill", (64, 12, 0)), ("bill", (2304, 12, 0)), ("bill", (100000, 12, 0)),
         ("hailstone", (27, 0)), ("hailstone", (97, 0)), ("hailstone", (77031, 0)),
         ("quest", (30, 24000 * 365 + 5, 64)), ("quest", (100, 2000000000, 2304)),
         # Outside the rewrites' ranges: the original loops run.
         ("xp_for", (-1, 7)), ("xp_for", (1001, 0)), ("bill", (-1, 12, 5)), ("time_of_day", (5,))]


def build(out, **env):
    subprocess.run([MCAML, os.path.join(HERE, "village.mcaml"), "-o", out], check=True,
                   stdout=subprocess.DEVNULL, env=dict(os.environ, **env))


def run(d, fn, args):
    """(result, commands, ticks) of one call, run to its end."""
    sim.DIR = d
    w = sim.World(chain_limit=65536)
    for i, a in enumerate(args):
        w.scores[f"param_{i}"] = a
    sim.run_function(w, fn)
    cost, ticks = w.chain_count, 1
    while w.scheduled:
        todo, w.scheduled = list(dict.fromkeys(w.scheduled)), []
        for t in todo:
            sim.run_function(w, t)
            cost += w.chain_count
        ticks += 1
    if w.chain_aborts:
        sys.exit(f"{fn}{args}: over the command limit")
    return w.scores["$ret"], cost, ticks


def main():
    with tempfile.TemporaryDirectory() as tmp:
        plain = os.path.join(tmp, "plain")
        build(plain, MCAML_REWRITES="")
        fast = sys.argv[1] if len(sys.argv) > 1 else os.path.join(tmp, "fast")
        if len(sys.argv) < 2:
            build(fast, MCAML_REWRITES=os.path.join(HERE, "rewrites"))
        print("| call | commands before | after | saved | times fewer | ticks before | after |")
        print("|---|--:|--:|--:|--:|--:|--:|")
        for fn, args in CALLS:
            (r0, c0, t0), (r1, c1, t1) = run(plain, fn, args), run(fast, fn, args)
            if r0 != r1:
                sys.exit(f"{fn}{args}: {r0} became {r1}")
            print(f"| `{fn}{str(args).replace(',)', ')')}` | {c0:,} | {c1:,} | {100 * (c0 - c1) / c0:.1f}% "
                  f"| {c0 / c1:,.1f} | {t0} | {t1} |")


if __name__ == "__main__":
    main()
