"""Comparing runs that do not finish (a game's main loop), in sim.py.

Two such runs have no final state, so they are compared at the calls that
make them endless: each call to a function on a call-graph cycle is a point
(observable state, commands so far). A correct candidate passes through the
same states in the same order; it may skip some (unrolling)."""
import copy
import re

import diff_sim
import mcequiv
sim = diff_sim.sim

SCRATCH = re.compile(r"\$(r\d+|arr_result|arr_set_val|fmul_t|code|apply_arg_\d+)$")
SCRATCH_STORAGE = ("mcaml:tmp", "mcaml:stk", "mcaml:sched", "@set")


class Stop(Exception):
    """Enough points."""


def on_cycle(d, fns):
    """The functions of `fns` that can call themselves."""
    out = set()
    for g in fns:
        text = (mcequiv._read(d, g) or b"").decode("utf-8", "replace")
        if any(g in mcequiv.reachable([d], h) for h in set(mcequiv._CALL.findall(text))):
            out.add(g)
    return out


def state(w, internal=SCRATCH):
    return ({k: v for k, v in w.scores.items() if not internal.match(k)},
            {k: copy.deepcopy(v) for k, v in w.storage.items() if k not in SCRATCH_STORAGE},
            len(w.say))


class Points:
    """`with Points(loops, most) as p:` records the points of the runs inside;
    raises `Stop` at the `most`-th. `cost` counts commands over all chains."""

    def __init__(self, loops, most, view=state):
        self.loops, self.most, self.view = loops, most, view
        self.points, self.past, self.world = [], 0, None

    def __enter__(self):
        self.real = sim.run_function

        def hook(world, name, depth=0, macros=None):
            if depth == 0:  # a new chain: its count starts at 0
                self.past += 0 if self.world is None else self.world.chain_count
                self.world = world
            # (The scheduler's names for a loop's copies and moved entries.)
            if re.sub(r"__(u\d+|e0)$", "", name) in self.loops:
                now = self.view(world)
                # (A pause enters the same function again in the same state.)
                if not self.points or self.points[-1][0] != now:
                    here = world.chain_count if depth else 0
                    self.points.append((now, self.past + here))
                    if len(self.points) >= self.most:
                        raise Stop
            return self.real(world, name, depth, macros)
        sim.run_function = hook
        return self

    def __exit__(self, *exc):
        sim.run_function = self.real
        return False


def match(ref, cand):
    """Pairs (i, j): point `j` of the candidate is point `i` of the reference,
    each the first possible one."""
    out, i = [], 0
    for j, (s, _) in enumerate(cand):
        k = next((k for k in range(i, len(ref)) if ref[k][0] == s), None)
        if k is not None:
            out.append((k, j))
            i = k + 1
    return out


def loop_cost(refdir, canddir, fn, names, roots, trial, limit=20_000):
    """(reference, candidate) commands up to the last point both runs of `fn`
    from `trial` pass, or None if there are not two such points."""
    runs = []
    for d, most in ((refdir, 2000), (canddir, 200)):
        with Points(on_cycle(d, mcequiv.reachable([d], fn)), most) as p:
            try:
                w = diff_sim.sim_run(d, fn, names, roots, trial, limit)
                if isinstance(w, tuple):
                    return None
            except Stop:
                pass
        runs.append(p.points)
    pairs = match(*runs)
    if len(pairs) < 2:
        return None
    i, j = pairs[-1]
    return runs[0][i][1], runs[1][j][1]
