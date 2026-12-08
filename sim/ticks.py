"""Tick-replay driver over sim.py: runs an entry point as one top-level
chain, then keeps running every `schedule function mcaml:<f> <d>t` it
left behind as later ticks, each a fresh top-level chain (as vanilla
does), until nothing is pending.

sim.py records only schedule TARGETS (World.scheduled); the delay of a
target is read from the build's own `schedule` lines (`delays(outdir)`).
Vanilla's default schedule mode is `replace`: rescheduling a pending
function moves it, so a target is pending at most once.

    from ticks import Ticker
    t = Ticker(world, outdir)
    t.run("bfs_start")          # entry chain, then nothing else yet
    t.advance_until(lambda w: ..., max_ticks=10000)

Every top-level chain (entry or tick) records its command count in
`Ticker.chains` as (tick, function, chain_count); aborts land in
world.chain_aborts as usual.
"""
import os
import re

import sim

_RE = re.compile(r'schedule function mcaml:(\S+) (\d+)t')


def delays(outdir: str) -> dict:
    """target -> delay in ticks, from every schedule line in the build
    (files found recursively; a nested build's targets are paths)."""
    out: dict = {}
    for root, _, names in os.walk(outdir):
        for n in names:
            if not n.endswith(".mcfunction"):
                continue
            with open(os.path.join(root, n)) as f:
                for line in f:
                    for m in _RE.finditer(line):
                        t, d = m.group(1), int(m.group(2))
                        if out.get(t, d) != d:
                            raise ValueError(
                                f"{t} scheduled with delays {out[t]} and {d}")
                        out[t] = d
    return out


class Ticker:
    def __init__(self, world, outdir: str):
        self.w = world
        self.delay = delays(outdir)
        self.tick = 0
        self.pending: dict = {}      # target -> due tick
        self.chains: list = []

    def _collect(self):
        for t in self.w.scheduled:
            self.pending.pop(t, None)            # replace mode
            self.pending[t] = self.tick + max(1, self.delay.get(t, 1))
        self.w.scheduled.clear()

    def run(self, name: str):
        """One top-level chain now (a /function at the current tick)."""
        self.w.scheduled.clear()
        sim.run_function(self.w, name)
        self.chains.append((self.tick, name, self.w.chain_count))
        self._collect()

    def step(self) -> bool:
        """Advance to the next tick with due work and run it; False if
        nothing is pending."""
        if not self.pending:
            return False
        self.tick = min(self.pending.values())
        due = [t for t, d in self.pending.items() if d == self.tick]
        for t in due:
            del self.pending[t]
        for t in due:
            self.w.scheduled.clear()
            sim.run_function(self.w, t)
            self.chains.append((self.tick, t, self.w.chain_count))
            self._collect()
        return True

    def drain(self, max_ticks: int = 100000, until=None) -> bool:
        """Run ticks until nothing is pending (or until(world) holds);
        False if max_ticks ran out first."""
        start = self.tick
        while self.pending:
            if until is not None and until(self.w):
                return True
            if self.tick - start > max_ticks:
                return False
            self.step()
        return True

    def tick_costs(self) -> dict:
        """tick -> total commands across that tick's chains (vanilla's
        limit is per chain; this is just for reporting)."""
        out: dict = {}
        for t, _, c in self.chains:
            out[t] = out.get(t, 0) + c
        return out
