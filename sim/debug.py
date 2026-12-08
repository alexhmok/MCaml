#!/usr/bin/env python3
"""Source-level step debugger for MCaml output, running on sim.py.

    python3 sim/debug.py <outdir> <fn> [ARG ...] [--no-debuginfo]
                         [--chain-limit N]

Runs `mcaml:<fn>` in the simulator with param_0.. = ARGs (after
`__globals_init`, untraced, if present). Commands are read from stdin, so
the debugger can be scripted (`... < cmds.txt`); when stdin is not a
terminal each command is echoed after the `(mdb)` prompt.

Positions come from the `# file:line` markers that MCAML_DEBUG_INFO=1
writes into the .mcfunction files. A *stop point* is the first command
after a marker whose `execute if/unless` guards pass at that moment, so
stepping skips source lines whose branch is not taken. Source variable
names come from <outdir>/debuginfo.json (MCAML_DEBUG_INFO's variable
map); without it, breakpoints and stepping still work and variables are
printed by raw score name.

Frames are logical MCaml functions: helper files (`f_callN` save/restore
wrappers, `f__body`, `f__contN`) fold into the function `f` they belong
to, and a tail call (`return run function`) replaces its caller's frame.
A caller frame's variables are read from the slots its `f_callN` helper
saved on `mcaml:stk frames`; a slot not saved there is dead across the
call and prints as <not preserved across call>.

`schedule function mcaml:g 1t` is emulated: after the entry function
returns, scheduled functions run as later ticks (tick_guard yields).

maxCommandChainLength is emulated per top-level run (the entry, and each
scheduled tick): --chain-limit N sets it (default: sim's, i.e. the
10,000,000 the packer sets; 65536 = vanilla; 0 = unlimited). When the
next command would overrun it, the debugger stops there with the call
stack intact (bt / info locals / print show the state after the last
command that fit); resuming drops the rest of the chain, as vanilla does.

Commands:
  break FILE:LINE | LINE | FN  (b)   set a breakpoint (FILE: path suffix)
  delete [N]                         delete breakpoint N (or all)
  info break | info locals | info frame
  run / start                        run the program / run and stop at the
                                     first source line
  continue (c)  step (s)  next (n)  finish (fin)  stepi (si)
  backtrace (bt, where)  frame N (f)  up  down
  print NAME (p)                     source variable in the selected frame
  print $rN | param_0 | <score>      raw scoreboard value
  print !r                           ref r (scores $ref_r_<N>)
  scores [SUBSTR]                    dump raw scores
  list (l)                           source around the selected frame
  quit (q)
"""
from __future__ import annotations

import json
import os
import re
import sys

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import sim  # noqa: E402

_HELPER_SUFFIX = re.compile(r'(_call\d+|__body|__cont\d+)$')
_GUARD = re.compile(
    r'(if|unless) (score \S+ \S+ matches \S+|score \S+ \S+ [<>=!]+ \S+ \S+'
    r'|data storage \S+ \S+) ')
_SAVE = re.compile(
    r'frames\[-1\]\.(\w+) int 1 run scoreboard players get (\S+) ')
_TAIL = re.compile(r'(^|\brun )return run function ')
MAX_TICKS = 10000


class _Quit(Exception):
    pass


def base_fn(name: str) -> str:
    while True:
        b = _HELPER_SUFFIX.sub('', name)
        if b == name:
            return name
        name = b


def guards_pass(world: sim.World, line: str) -> bool:
    """Would this line's leading execute if/unless chain run its command?"""
    if not line.startswith('execute '):
        return True
    rest = line[8:]
    while True:
        m = _GUARD.match(rest)
        if not m:
            return True
        ok = sim._eval_condition(world, m.group(2))
        if (m.group(1) == 'if') != ok:
            return False
        rest = rest[m.end():]
        if rest.startswith('run '):
            return True


class Phys:
    def __init__(self, name: str, tail: bool):
        self.name = name
        self.tail = tail
        self.pending = None     # marker seen, stop point not reached yet
        self.marker = None      # last stop point's (file, line)
        self.called = False     # has this file dispatched a call yet?


class Frame:
    def __init__(self, fn: str):
        self.fn = fn
        self.phys: list[Phys] = []

    @property
    def marker(self):
        for p in reversed(self.phys):
            if p.marker is not None:
                return p.marker
        return None


class Debugger:
    def __init__(self, outdir: str, entry: str, args: list[int],
                 use_debuginfo: bool = True, chain_limit="default"):
        self.chain_limit = chain_limit
        self.outdir = os.path.abspath(outdir)
        sim.DIR = self.outdir
        self.entry = entry
        self.args = args
        self.info = None
        path = os.path.join(self.outdir, 'debuginfo.json')
        if use_debuginfo and os.path.exists(path):
            with open(path) as f:
                self.info = json.load(f)
        self.bps: list[dict] = []
        self.bp_next = 1
        self.interactive = sys.stdin.isatty()
        self.world = None
        self.running = False
        self._save_maps: dict[str, dict[str, str]] = {}
        self._src_cache: dict[str, list[str]] = {}
        self._marked = None

    # ---- output / input ----

    def out(self, s: str = '') -> None:
        print(s, flush=True)

    def read_cmd(self):
        try:
            line = input('(mdb) ' if self.interactive else '')
        except EOFError:
            return None
        if not self.interactive:
            self.out(f'(mdb) {line}')
        return line.strip()

    # ---- frames ----

    def frames(self) -> list[Frame]:
        """Logical frames, innermost last."""
        fs: list[Frame] = []
        for p in self.phys:
            b = base_fn(p.name)
            if fs and p.tail:
                fs[-1] = Frame(b)
            elif fs and p.name != b and fs[-1].fn == b:
                fs[-1].phys.append(p)
                continue
            else:
                fs.append(Frame(b))
            fs[-1].phys.append(p)
        return fs

    def save_map(self, helper: str) -> dict[str, str]:
        if helper not in self._save_maps:
            m = {}
            for line in sim.load(helper):
                g = _SAVE.search(line)
                if g:
                    m[g.group(2)] = g.group(1)
            self._save_maps[helper] = m
        return self._save_maps[helper]

    def slot_value(self, fr: Frame, slot: str):
        """Value of [slot] in logical frame [fr]: the saved stack copy once
        one of its `_callN` helpers has dispatched the call (the callee
        clobbers the scoreboard slots until the helper restores them),
        otherwise the live scoreboard — including inside a helper that is
        still saving, before its call."""
        top = fr.phys[-1]
        if not re.search(r'_call\d+$', top.name) or not top.called:
            return self.world.scores.get(slot, 0)
        idx = 0
        for p in self.phys:
            if re.search(r'_call\d+$', p.name):
                idx += 1
            if p is top:
                break
        field = self.save_map(top.name).get(slot)
        if field is None:
            return '<not preserved across call>'
        try:
            stk = sim.storage_get(self.world, 'mcaml:stk', 'frames')
            return stk[idx - 1][field]
        except (TypeError, IndexError, KeyError):
            return '<frame unavailable>'

    # ---- variables ----

    def visible(self, fr: Frame) -> list[tuple[str, str]]:
        """(source name, slot) pairs live at [fr]'s current line."""
        if self.info is None or fr.marker is None:
            return []
        fn = self.info['functions'].get(fr.fn)
        if fn is None:
            return []
        file, line = fr.marker
        res = []
        for slot, es in fn['slots'].items():
            for e in es:
                if e['file'] == file and any(lo <= line <= hi
                                             for lo, hi in e['lines']):
                    res.append((e['name'], slot))
        return sorted(res)

    def print_var(self, name: str, fr: Frame) -> None:
        if name.startswith('!'):
            r = name[1:]
            pat = re.compile(r'^\$ref_' + re.escape(r) + r'_\d+$')
            hits = sorted(k for k in self.world.scores if pat.match(k))
            if not hits:
                self.out(f'No ref "{r}" in the scoreboard.')
            for k in hits:
                suffix = f'  ({k})' if len(hits) > 1 else ''
                self.out(f'!{r} = {self.world.scores[k]}{suffix}')
            return
        if name.startswith('$') or name.startswith('param_') \
                or name in self.world.scores:
            self.out(f'{name} = {self.world.scores.get(name, 0)}')
            return
        if self.info is None:
            self.out(f'No debuginfo.json: source names unavailable '
                     f'(try print $rN or a score name).')
            return
        hits = [(n, s) for n, s in self.visible(fr) if n == name]
        if not hits:
            known = any(e['name'] == name
                        for es in self.info['functions']
                        .get(fr.fn, {}).get('slots', {}).values()
                        for e in es)
            if known:
                self.out(f'{name} = <optimized out at this line>')
            else:
                self.out(f'No symbol "{name}" in {fr.fn}.')
            return
        for n, s in hits:
            self.out(f'{n} = {self.slot_value(fr, s)}  ({s})')

    # ---- source display ----

    def src_lines(self, file: str):
        if file not in self._src_cache:
            try:
                with open(file) as f:
                    self._src_cache[file] = f.read().splitlines()
            except OSError:
                self._src_cache[file] = []
        return self._src_cache[file]

    def where(self, fr: Frame) -> str:
        if fr.marker is None:
            return f'{fr.fn} (no source position)'
        file, line = fr.marker
        return f'{fr.fn} at {os.path.basename(file)}:{line}'

    def show_line(self, fr: Frame) -> None:
        if fr.marker is None:
            return
        file, line = fr.marker
        src = self.src_lines(file)
        if 0 < line <= len(src):
            self.out(f'{line}\t{src[line - 1]}')

    def list_src(self, fr: Frame) -> None:
        if fr.marker is None:
            self.out('No source position.')
            return
        file, line = fr.marker
        src = self.src_lines(file)
        if not src:
            self.out(f'Cannot read {file}.')
        for i in range(max(1, line - 4), min(len(src), line + 4) + 1):
            mark = '=>' if i == line else '  '
            self.out(f'{mark}{i:4}\t{src[i - 1]}')

    # ---- breakpoints ----

    def add_break(self, spec: str) -> None:
        bp = {'id': self.bp_next, 'spec': spec, 'hits': 0}
        m = re.match(r'^(?:(.+):)?(\d+)$', spec)
        if m:
            bp['file'], bp['line'] = m.group(1), int(m.group(2))
        else:
            bp['fn'] = spec
        self.bp_next += 1
        self.bps.append(bp)
        self.out(f'Breakpoint {bp["id"]} at {spec}')
        if 'line' in bp and not any(
                self.bp_matches(bp, m) for m in self.marked_lines()):
            self.out(f'Note: no code is marked for line {bp["line"]} '
                     '(e.g. a line holding only a variable or literal); '
                     'the breakpoint will not be hit.')
        elif 'fn' in bp and not os.path.exists(
                os.path.join(self.outdir, f'{spec}.mcfunction')):
            self.out(f'Note: no function "{spec}" in {self.outdir}.')

    def marked_lines(self) -> set:
        if self._marked is None:
            self._marked = set()
            for n in os.listdir(self.outdir):
                if n.endswith('.mcfunction'):
                    for _, m in sim.load_annotated(n[:-len('.mcfunction')]):
                        if m is not None:
                            self._marked.add(m)
        return self._marked

    @staticmethod
    def bp_matches(bp: dict, marker) -> bool:
        file, line = marker
        if bp.get('line') != line:
            return False
        f = bp['file']
        return (f is None or file == f or file.endswith('/' + f)
                or os.path.abspath(f) == file)

    def bp_at_marker(self, marker) -> dict | None:
        for bp in self.bps:
            if self.bp_matches(bp, marker):
                return bp
        return None

    # ---- sim.TRACE hooks ----

    def enter(self, world, name, depth):
        p = Phys(name, self.next_tail)
        self.next_tail = False
        if self.phys:
            self.phys[-1].called = True
        before = self.frames()
        self.phys.append(p)
        after = self.frames()
        # Function breakpoint: a new logical frame for fn (a tail self-
        # call of a loop doesn't count as a new call).
        new_call = len(after) > len(before) or (
            p.tail and before and before[-1].fn != after[-1].fn)
        if new_call:
            for bp in self.bps:
                if bp.get('fn') == after[-1].fn:
                    self.pending_fn_bp = (bp, len(after))

    def line(self, world, name, idx, line, marker, depth):
        self.flush_say()
        self.next_tail = bool(_TAIL.search(line))
        p = self.phys[-1]
        if marker is not None:
            p.pending = marker
        if world.chain_limit is not None \
                and world.chain_count >= world.chain_limit:
            # This command would overrun maxCommandChainLength: stop with
            # the call stack intact; the world is the state after the
            # last command that fit. Resuming drops the rest of the chain.
            if p.pending is not None and guards_pass(world, line):
                p.marker, p.pending = p.pending, None
            self.out(f'[chain limit reached] maxCommandChainLength '
                     f'{world.chain_limit} used up; next command would '
                     f'overrun:')
            self.out(f'  {name}: {line}')
            self.stop('Stopped in ')
            return
        if self.mode == 'stepi':
            if p.pending is not None and guards_pass(world, line):
                p.marker, p.pending = p.pending, None
            self.stop(None, cmd=line)
            return
        if p.pending is None or not guards_pass(world, line):
            return
        p.marker, p.pending = p.pending, None
        fs = self.frames()
        bp = self.bp_at_marker(p.marker)
        if bp is None and self.pending_fn_bp is not None \
                and self.pending_fn_bp[1] == len(fs) \
                and self.pending_fn_bp[0]['fn'] == fs[-1].fn:
            bp = self.pending_fn_bp[0]
        self.pending_fn_bp = None if bp is not None else self.pending_fn_bp
        if bp is not None:
            bp['hits'] += 1
            self.stop(f'Breakpoint {bp["id"]}, ')
        elif self.mode == 'step' or (
                self.mode == 'next' and len(fs) <= self.mode_depth):
            self.stop('')

    def exit(self, world, name, depth):
        if self.quitting:
            return
        self.phys.pop()
        if world.chain_overrun:
            return      # unwinding a chain cut off by the limit
        self.flush_say()
        if self.mode == 'finish' and len(self.frames()) < self.mode_depth:
            self.out(f'Run till exit from {self.finish_from}')
            self.out(f'Value returned: $ret = {world.scores.get("$ret", 0)}')
            self.mode = 'step'
            if self.phys:
                self.stop('', show_src=True)

    # ---- stopping / command loop ----

    def flush_say(self) -> None:
        w = self.world
        while self.said < len(w.say):
            self.out(f'[say] {w.say[self.said]}')
            self.said += 1

    def stop(self, reason, cmd=None, show_src=True) -> None:
        fs = self.frames()
        self.sel = len(fs) - 1
        fr = fs[-1]
        if reason is not None:
            self.out(f'{reason}{self.where(fr)}')
            if show_src:
                self.show_line(fr)
        else:
            self.out(f'{fr.phys[-1].name}: {cmd}')
        self.repl(stopped=True)

    def repl(self, stopped: bool) -> None:
        while True:
            line = self.read_cmd()
            if line is None:
                if stopped:
                    self.quitting = True
                    raise _Quit()
                return
            if not line:
                continue
            parts = line.split(None, 1)
            c, arg = parts[0], (parts[1].strip() if len(parts) > 1 else '')
            if c in ('q', 'quit'):
                if stopped:
                    self.quitting = True
                    raise _Quit()
                raise SystemExit(0)
            if c in ('b', 'break'):
                if arg:
                    self.add_break(arg)
                else:
                    self.out('usage: break FILE:LINE | LINE | FN')
            elif c in ('delete', 'd'):
                if arg:
                    self.bps = [b for b in self.bps if str(b['id']) != arg]
                else:
                    self.bps = []
            elif c == 'info' and arg.startswith('b'):
                if not self.bps:
                    self.out('No breakpoints.')
                for b in self.bps:
                    self.out(f'{b["id"]}\t{b["spec"]}\thit {b["hits"]} time(s)')
            elif c in ('run', 'r', 'start'):
                if stopped:
                    self.out('The program is already running.')
                    continue
                self.launch(stop_first=(c == 'start'))
            elif c in ('h', 'help'):
                self.out(__doc__.split('Commands:', 1)[1].rstrip())
            elif not stopped:
                if c in ('scores',):
                    self.dump_scores(arg)
                elif c in ('p', 'print') and self.world is not None and \
                        (arg.startswith('$') or arg.startswith('param_')):
                    self.out(f'{arg} = {self.world.scores.get(arg, 0)}')
                else:
                    self.out('The program is not being run.')
            elif c in ('c', 'continue'):
                self.mode = 'continue'
                return
            elif c in ('s', 'step'):
                self.mode = 'step'
                return
            elif c in ('n', 'next'):
                self.mode = 'next'
                self.mode_depth = len(self.frames())
                return
            elif c in ('si', 'stepi'):
                self.mode = 'stepi'
                return
            elif c in ('fin', 'finish'):
                fs = self.frames()
                if len(fs) <= 1:
                    self.out('"finish" not meaningful in the outermost frame.')
                    continue
                self.mode = 'finish'
                self.mode_depth = len(fs)
                self.finish_from = f'#0  {self.where(fs[-1])}'
                return
            elif c in ('bt', 'backtrace', 'where'):
                fs = self.frames()
                for i, fr in enumerate(reversed(fs)):
                    self.out(f'#{i}  {self.where(fr)}')
            elif c in ('f', 'frame', 'up', 'down'):
                fs = self.frames()
                depth = len(fs) - 1 - self.sel
                if c == 'up':
                    depth += int(arg or 1)
                elif c == 'down':
                    depth -= int(arg or 1)
                elif arg:
                    depth = int(arg)
                depth = max(0, min(len(fs) - 1, depth))
                self.sel = len(fs) - 1 - depth
                self.out(f'#{depth}  {self.where(fs[self.sel])}')
                self.show_line(fs[self.sel])
            elif c in ('p', 'print'):
                if not arg:
                    self.out('usage: print NAME')
                else:
                    self.print_var(arg, self.frames()[self.sel])
            elif c == 'info' and arg.startswith('l'):
                fr = self.frames()[self.sel]
                if self.info is None:
                    self.out('No debuginfo.json: source names unavailable.')
                vs = self.visible(fr)
                if self.info is not None and not vs:
                    self.out('No locals.')
                for n, s in vs:
                    self.out(f'{n} = {self.slot_value(fr, s)}  ({s})')
            elif c == 'info' and arg.startswith('f'):
                fr = self.frames()[self.sel]
                self.out(f'{self.where(fr)}; files: '
                         + ' > '.join(p.name for p in fr.phys))
            elif c in ('l', 'list'):
                self.list_src(self.frames()[self.sel])
            elif c == 'scores':
                self.dump_scores(arg)
            else:
                self.out(f'Undefined command: "{c}". Try "help".')

    def dump_scores(self, sub: str) -> None:
        if self.world is None:
            self.out('The program is not being run.')
            return
        for k in sorted(self.world.scores):
            if sub in k:
                self.out(f'{k} = {self.world.scores[k]}')

    # ---- running ----

    def launch(self, stop_first: bool) -> None:
        self.world = w = sim.World(chain_limit=self.chain_limit)
        self.phys: list[Phys] = []
        self.mode = 'step' if stop_first else 'continue'
        self.mode_depth = 0
        self.next_tail = False
        self.pending_fn_bp = None
        self.quitting = False
        self.said = 0
        self.sel = 0
        for bp in self.bps:
            bp['hits'] = 0
        sim.TRACE = None
        if os.path.exists(os.path.join(self.outdir, '__globals_init.mcfunction')):
            sim.run_function(w, '__globals_init')
        w.say.clear()
        w.scheduled.clear()
        for i, a in enumerate(self.args):
            w.scores[f'param_{i}'] = a
        sim.TRACE = self
        try:
            self.run_chain(self.entry)
            ticks = 0
            while w.scheduled and ticks < MAX_TICKS:
                ticks += 1
                todo, w.scheduled = w.scheduled, []
                for name in todo:
                    self.out(f'[tick {ticks}] scheduled mcaml:{name}')
                    self.run_chain(name)
            self.flush_say()
            self.out(f'[program exited] {self.entry} returned '
                     f'$ret = {w.scores.get("$ret", 0)}')
        except _Quit:
            self.out('[program killed]')
        finally:
            sim.TRACE = None
            self.phys = []

    def run_chain(self, name: str) -> None:
        """One top-level run (a fresh command chain)."""
        w = self.world
        n = len(w.chain_aborts)
        sim.run_function(w, name)
        if len(w.chain_aborts) > n:
            a = w.chain_aborts[-1]
            self.phys = []
            self.flush_say()
            self.out(f'[chain limit] maxCommandChainLength {a["limit"]} '
                     f'exceeded in mcaml:{a["at"]} (run of mcaml:{name}); '
                     'rest of the chain dropped')
            self.out('  call stack: ' + ' > '.join(a['stack']))

    def main(self) -> None:
        if self.info is None:
            self.out('(no debuginfo.json: location-only debugging; '
                     'variables by raw score name)')
        try:
            self.repl(stopped=False)
        except _Quit:
            pass


def main(argv: list[str]) -> int:
    use_info = '--no-debuginfo' not in argv
    argv = [a for a in argv if a != '--no-debuginfo']
    chain_limit = "default"
    if '--chain-limit' in argv:
        i = argv.index('--chain-limit')
        n = int(argv[i + 1])
        chain_limit = n if n > 0 else None
        del argv[i:i + 2]
    if len(argv) < 2:
        print(__doc__)
        return 2
    outdir, entry = argv[0], argv[1]
    if not os.path.exists(os.path.join(outdir, f'{entry}.mcfunction')):
        print(f'no {entry}.mcfunction in {outdir}')
        return 2
    Debugger(outdir, entry, [int(a) for a in argv[2:]], use_info,
             chain_limit).main()
    return 0


if __name__ == '__main__':
    sys.exit(main(sys.argv[1:]))
