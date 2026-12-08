"""Minecraft command simulator for MCaml-compiled .mcfunction files.

Simulates the subset of Minecraft commands that the MCaml compiler emits:
scoreboard operations, NBT storage, function dispatch, execute chains,
macro substitution, tick_guard return, and frame-stack save/restore.
"""
from __future__ import annotations

import os
import re
import sys

sys.setrecursionlimit(200000)

DIR: str = ""

# Optional execution tracer (sim/debug.py). None for ordinary runs, which
# then take exactly the untraced path. When set, run_function calls
#   TRACE.enter(world, name, depth)            before a file's first line
#   TRACE.line(world, name, idx, line, marker, depth)  before each line
#   TRACE.exit(world, name, depth)             when the file returns
# where [marker] is the `# file:line` source marker (MCAML_DEBUG_INFO)
# that immediately precedes the line, as (file, line), or None.
TRACE = None


class _ReturnFromFunction(Exception):
    def __init__(self, value: int = 0):
        self.value = value


class _CommandFailed(Exception):
    """A command that THROWS in vanilla (`/=` or `%=` by zero, a failing
    terminal `execute if`, `scoreboard players get` on an unset score). Its
    `execute store` callback receives (success=false, result=0) and the
    function goes on with the next line. Semantics follow the decompiled
    26.3 server (verify/README.md, "Validation against the decompiled
    server")."""


# Result of an `execute` chain whose INTERMEDIATE condition failed: vanilla's
# BuildContexts yields no sources, so nothing runs and no `store` callback
# fires (the store target keeps its value). A nested `run execute …` is one
# flattened chain, so an inner gate failure propagates out unchanged.
_NOT_FIRED = object()


class _ChainLimit(Exception):
    """maxCommandChainLength exceeded: vanilla discards the rest of the
    chain (server log: "Command execution stopped due to limit").
    Raised BEFORE the overrunning command runs, so the world is left
    exactly as it was after the last command within the limit. Each
    function level it unwinds through records itself in [stack]."""

    def __init__(self, command: str):
        super().__init__(command)
        self.command = command
        self.stack: list[str] = []


# maxCommandChainLength emulation (calibrated on a vanilla 26.3 headless
# server, 2026-12-08: verify/diff_server.py chain-cases / chain,
# tools/MANUAL_TEST.md step 8; per-form costs in verify/tests/chain_cost/). Vanilla gives every top-level run (a /function from chat, RCON
# or a command block, a datapack tick/load tag entry, or one `schedule`d
# function firing) a fresh quota of commands, and charges:
#   * 1 per function INVOCATION (the top-level run itself, and each
#     `function` call, plain, `with storage`, or as an execute/return-run
#     terminal); the `function` line costs nothing on top;
#   * 1 per execute SUBCOMMAND (`if`, `unless`, `store …`) — every
#     subcommand of the flattened chain (nested `run execute …` included),
#     even after an earlier condition has failed: `execute if A unless B
#     run cmd` costs 2 when A is false, not 1;
#   * 1 for the terminal command when the chain reaches it (all gates
#     passed), including a terminal condition (`execute store success …
#     if score …`) and a command that fails; `return <n>` costs 0, and
#     `run` / `return run` are free wrappers around the command they run;
#   * nothing for `#` comment lines.
# A plain command line therefore costs 1, as before. Before each command
# (even a free one such as `return 0`) vanilla checks the quota; once it
# is used up the rest of the chain is silently dropped ("Command
# execution stopped due to limit" in the server log — printed even when
# the quota runs out exactly on the last command). Execute subcommands
# have no side effects, so dropping mid-line leaves the world as it was
# after the last complete command. The sim raises _ChainLimit BEFORE the
# first command that does not fit; World.chain_count is then the limit.
# Not modelled: entity selectors (`execute as/at @e…` fork once per
# entity; the sim charges such a line like a plain command).
#
# The default limit is what tools/pack_datapack.py's init.mcfunction sets
# at load (10,000,000); vanilla's own default is 65536.
# MCAML_SIM_CHAIN_LIMIT overrides it (0 = unlimited).
CHAIN_LIMIT_PACK_DEFAULT = 10_000_000
CHAIN_LIMIT_VANILLA = 65536


def _default_chain_limit() -> int | None:
    v = os.environ.get("MCAML_SIM_CHAIN_LIMIT")
    if v is None:
        return CHAIN_LIMIT_PACK_DEFAULT
    n = int(v)
    return n if n > 0 else None


# Unmodeled world-mutating commands recorded into World.viz (see below).
_VIZ_COMMANDS = ("setblock ", "fill ", "summon ", "kill ", "particle ",
                 "tellraw ")


class World:
    def __init__(self, chain_limit: int | None | str = "default"):
        # Commands allowed per top-level run (None = unlimited).
        self.chain_limit: int | None = (
            _default_chain_limit() if chain_limit == "default" else chain_limit)
        # Commands counted in the current/last top-level run.
        self.chain_count: int = 0
        # One record per top-level run cut off by the limit:
        # {"function": entry name, "at": file the cut hit, "limit": n}.
        self.chain_aborts: list[dict] = []
        # True while a chain cut off by the limit is unwinding.
        self.chain_overrun: bool = False
        self.scores: dict[str, int] = {"$c256": 256}
        self.storage: dict[str, dict] = {}
        self.say: list[str] = []
        # World-mutating commands (setblock/fill/...) are not modeled, but
        # executed ones are logged here so tests can assert on the
        # visualization command stream.
        self.viz: list[str] = []
        # `schedule function mcaml:<f> ...` targets, in execution order.
        # The sim does not run them (schedule is a no-op); drivers that
        # emulate ticks (sim/debug.py) may.
        self.scheduled: list[str] = []


def load(name: str) -> list[str]:
    """The commands of <DIR>/<name>.mcfunction, `#` lines (comments;
    MCAML_DEBUG_INFO's `# file:line` markers) dropped."""
    return [e[0] for e in _function(name, fresh_ok=False)]


def _wrap32(n: int) -> int:
    """Scoreboard values are Java 32-bit ints: += -= *= wrap two's-
    complement (and floorDiv's MIN_INT / -1 case wraps to MIN_INT).
    Python ints are unbounded, so every arithmetic result must wrap
    or the sim diverges from vanilla on overflow. Mirrors
    const_fold.ml's wrap32 (fold/runtime/sim parity)."""
    m = n & 0xFFFFFFFF
    return m - 0x100000000 if m >= 0x80000000 else m


def _floor_div(a: int, b: int) -> int:
    """Vanilla scoreboard /= is Math.floorDiv (confirmed in-game
    2026-07-07 on 1.21.x via mc_test_suite t05), not Java's truncating
    int division. Python // is already floor. A zero divisor never gets
    here: `/=` by zero throws (`arguments.operation.div0`, see the
    operation op)."""
    return a // b


def _floor_mod(a: int, b: int) -> int:
    """Vanilla scoreboard %= is Math.floorMod (confirmed in-game via
    mc_test_suite t08; decompiled 26.3 `Mth.positiveModulo` is
    `Math.floorMod`): result takes the divisor's sign. Zero divisor: see
    _floor_div."""
    return a - _floor_div(a, b) * b


def _storage_root(world: World, sid: str) -> dict:
    if sid not in world.storage:
        world.storage[sid] = {}
    return world.storage[sid]


_PATH_RE = re.compile(r'^(.+?)\[(-?\d+)\]$')
_PATHS: dict[str, list] = {}


def _path_parts(path: str) -> list:
    parts = _PATHS.get(path)
    if parts is None:
        parts = []
        for part in re.split(r'\.', path):
            m = _PATH_RE.match(part)
            parts.append((m.group(1), int(m.group(2))) if m else (part, None))
        _PATHS[path] = parts
    return parts


def _resolve_path(root: dict, path: str, create: bool = True):
    parts = _path_parts(path)
    last = len(parts) - 1
    obj = root
    for i, (key, idx_s) in enumerate(parts):
        if idx_s is not None:
            if i < last:
                lst = obj[key]
                idx = idx_s if idx_s >= 0 else len(lst) + idx_s
                obj = lst[idx]
            else:
                return obj, key, idx_s
        else:
            if i < last:
                if create and key not in obj:
                    obj[key] = {}
                obj = obj[key]
            else:
                return obj, key, None
    return root, path, None


def storage_get(world: World, sid: str, path: str):
    root = _storage_root(world, sid)
    obj, key, idx = _resolve_path(root, path)
    if idx is not None:
        lst = obj[key]
        real_idx = idx if idx >= 0 else len(lst) + idx
        return lst[real_idx]
    return obj.get(key)


def storage_set_value(world: World, sid: str, path: str, value) -> None:
    root = _storage_root(world, sid)
    obj, key, idx = _resolve_path(root, path)
    if idx is not None:
        lst = obj[key]
        real_idx = idx if idx >= 0 else len(lst) + idx
        lst[real_idx] = value
    else:
        obj[key] = value


def storage_set_scalar(world: World, sid: str, path: str, value: int) -> None:
    storage_set_value(world, sid, path, value)


def _parse_nbt_value(s: str):
    s = s.strip()
    if s.startswith('['):
        inner = s[1:-1].strip()
        if not inner:
            return []
        return [_parse_nbt_value(x.strip()) for x in inner.split(',')]
    if s.startswith('{'):
        result = {}
        inner = s[1:-1].strip()
        if not inner:
            return result
        for pair in _split_nbt_compound(inner):
            k, v = pair.split(':', 1)
            result[k.strip()] = _parse_nbt_value(v.strip())
        return result
    try:
        return int(s)
    except ValueError:
        return s


def _split_nbt_compound(s: str) -> list[str]:
    parts = []
    depth = 0
    current = []
    for ch in s:
        if ch in ('{', '['):
            depth += 1
            current.append(ch)
        elif ch in ('}', ']'):
            depth -= 1
            current.append(ch)
        elif ch == ',' and depth == 0:
            parts.append(''.join(current))
            current = []
        else:
            current.append(ch)
    if current:
        parts.append(''.join(current))
    return parts


def _check_data_exists(world: World, sid: str, path: str) -> bool:
    try:
        root = _storage_root(world, sid)
        obj, key, idx = _resolve_path(root, path)
        if idx is not None:
            lst = obj.get(key)
            if lst is None:
                return False
            real_idx = idx if idx >= 0 else len(lst) + idx
            return 0 <= real_idx < len(lst)
        return key in obj
    except (KeyError, IndexError, TypeError):
        return False


# ---------------------------------------------------------------------------
# Execution: each command text is parsed ONCE into a closure
#   op(world, depth, macros) -> int | None
# (the int is the command's result, used by `execute store`). The parse
# mirrors the original text interpreter case for case and in the same
# order — tools/verify_sim.py checks the two are indistinguishable — but
# runs at load time instead of on every execution. Ops are cached by
# command text; macro lines are compiled per substituted text.
# Ops look `run_function` up as a module global at call time (wrappers,
# e.g. the verify_sim harness, may replace it).
# ---------------------------------------------------------------------------

def _op_return0(world, depth, macros):
    raise _ReturnFromFunction(0)


def _noop(world, depth, macros):
    return None


_RE_SCHED = re.compile(r'schedule function mcaml:(\S+)')
_RE_SET = re.compile(r'scoreboard players set (\S+) (\S+) (-?\d+)$')
_RE_GET = re.compile(r'scoreboard players get (\S+) (\S+)$')
_RE_ADD = re.compile(r'scoreboard players add (\S+) (\S+) (-?\d+)$')
_RE_REMOVE = re.compile(r'scoreboard players remove (\S+) (\S+) (-?\d+)$')
_RE_OPER = re.compile(
    r'scoreboard players operation (\S+) (\S+) ([+\-*/%<>=]+) (\S+) (\S+)$')
_RE_FUNC_WITH = re.compile(r'function mcaml:(\S+) with storage (\S+) (\S+)$')
_RE_FUNC = re.compile(r'function mcaml:(\S+)$')
_RE_DSET = re.compile(r'data modify storage (\S+) (.+?) set value (.+)$')
_RE_DAPPEND = re.compile(r'data modify storage (\S+) (.+?) append value (.+)$')
_RE_DREMOVE = re.compile(r'data remove storage (\S+) (.+)$')
_RE_DGET = re.compile(r'data get storage (\S+) (.+?) (-?\d+)$')


def _nbt_factory(text: str):
    """Fresh value per execution for mutable NBT (lists/compounds are
    mutated in place later, e.g. `append`); constants are shared."""
    v = _parse_nbt_value(text)
    if isinstance(v, (list, dict)):
        return lambda: _parse_nbt_value(text)
    return lambda: v


def _compile_plain(cmd: str):
    if cmd == 'return 0':
        return _op_return0

    # return run <command> — execute the command, then return from the
    # current function (MC 1.20.5+). MCaml emits this for every TTail
    # dispatch so the caller frame cannot fall through into the guarded
    # lines that follow the tail call in the file.
    if cmd.startswith('return run '):
        inner = _compile_line(cmd[len('return run '):])

        def op(world, depth, macros):
            # ReturnFromCommandCustomModifier discards the frame BEFORE the
            # inner command runs: the function returns even if it fails.
            try:
                inner(world, depth, macros)
            except _CommandFailed:
                pass
            raise _ReturnFromFunction(0)
        return op

    if cmd.startswith('say '):
        text = cmd[4:]

        def op(world, depth, macros):
            world.say.append(text)
        return op

    # schedule — no-op in sim (recorded for tick-emulating drivers)
    if cmd.startswith('schedule '):
        m = _RE_SCHED.match(cmd)
        if not m:
            return _noop
        target = m.group(1)

        def op(world, depth, macros):
            world.scheduled.append(target)
        return op

    m = _RE_SET.match(cmd)
    if m:
        name, val = m.group(1), int(m.group(3))

        def op(world, depth, macros):
            world.scores[name] = val
            return val
        return op

    m = _RE_GET.match(cmd)
    if m:
        name = m.group(1)

        def op(world, depth, macros):
            r = world.scores.get(name)
            if r is None:           # ScoreboardCommand.getScore: no value
                raise _CommandFailed()
            return r
        return op

    m = _RE_ADD.match(cmd) or _RE_REMOVE.match(cmd)
    if m:
        name = m.group(1)
        val = int(m.group(3)) if m.re is _RE_ADD else -int(m.group(3))

        def op(world, depth, macros):
            sc = world.scores
            r = _wrap32(sc.get(name, 0) + val)
            sc[name] = r
            return r
        return op

    m = _RE_OPER.match(cmd)
    if m:
        d, o, src = m.group(1), m.group(3), m.group(4)
        # performOperation getOrCreate's BOTH scores: an unset target or
        # source becomes a real 0 (observable by later conditions).
        if o == '=':
            def op(world, depth, macros):
                sc = world.scores
                sc.setdefault(d, 0)
                r = sc.setdefault(src, 0)
                sc[d] = r
                return r
        elif o == '><':
            def op(world, depth, macros):
                sc = world.scores
                a, b = sc.setdefault(d, 0), sc.setdefault(src, 0)
                sc[d], sc[src] = b, a
                return b
        elif o in ('/=', '%='):
            f = (lambda a, b: _wrap32(_floor_div(a, b))) if o == '/=' else _floor_mod

            def op(world, depth, macros):
                sc = world.scores
                a, b = sc.setdefault(d, 0), sc.setdefault(src, 0)
                if b == 0:
                    # `arguments.operation.div0`: throws BEFORE writing, so
                    # the target keeps its value (MCaml's `a / 0` is `a`).
                    raise _CommandFailed()
                r = f(a, b)
                sc[d] = r
                return r
        else:
            f = {
                '+=': lambda a, b: _wrap32(a + b),
                '-=': lambda a, b: _wrap32(a - b),
                '*=': lambda a, b: _wrap32(a * b),
                '<': min,
                '>': max,
            }.get(o, lambda a, b: a)

            def op(world, depth, macros):
                sc = world.scores
                r = f(sc.setdefault(d, 0), sc.setdefault(src, 0))
                sc[d] = r
                return r
        return op

    m = _RE_FUNC_WITH.match(cmd)
    if m:
        fname, sid, path = m.group(1), m.group(2), m.group(3)

        def op(world, depth, macros):
            macro_data = storage_get(world, sid, path)
            if not isinstance(macro_data, dict):
                macro_data = {}
            run_function(world, fname, depth + 1, macros=macro_data)
        return op

    m = _RE_FUNC.match(cmd)
    if m:
        fname = m.group(1)

        def op(world, depth, macros):
            run_function(world, fname, depth + 1)
        return op

    m = _RE_DSET.match(cmd)
    if m:
        sid, path, new = m.group(1), m.group(2), _nbt_factory(m.group(3))

        def op(world, depth, macros):
            storage_set_value(world, sid, path, new())
        return op

    m = _RE_DAPPEND.match(cmd)
    if m:
        sid, path, new = m.group(1), m.group(2), _nbt_factory(m.group(3))

        def op(world, depth, macros):
            root = _storage_root(world, sid)
            obj, key, idx = _resolve_path(root, path)
            if key not in obj:
                obj[key] = []
            obj[key].append(new())
        return op

    m = _RE_DREMOVE.match(cmd)
    if m:
        sid, path = m.group(1), m.group(2)

        def op(world, depth, macros):
            root = _storage_root(world, sid)
            obj, key, idx = _resolve_path(root, path)
            if idx is not None:
                lst = obj[key]
                real_idx = idx if idx >= 0 else len(lst) + idx
                lst.pop(real_idx)
            else:
                obj.pop(key, None)
        return op

    m = _RE_DGET.match(cmd)
    if m:
        sid, path, scale = m.group(1), m.group(2), int(m.group(3))

        def op(world, depth, macros):
            val = storage_get(world, sid, path)
            if val is None:
                return 0
            return int(val) * scale
        return op

    for _p in _VIZ_COMMANDS:
        if cmd.startswith(_p):
            def op(world, depth, macros):
                world.viz.append(cmd)
            return op

    return _noop


def _apply_macros(line: str, macros: dict | None) -> str:
    if line.startswith('$'):
        line = line[1:]
    if macros:
        for k, v in macros.items():
            line = line.replace(f'$({k})', str(v))
    return line


def _store_value(world: World, store_mode: str, store_target: tuple, val: int) -> None:
    if store_target[0] == 'score':
        world.scores[store_target[1]] = val
    elif store_target[0] == 'storage':
        _, sid, path, scale = store_target
        storage_set_scalar(world, sid, path, val * scale)


# --- conditions ---

_RE_C_RANGE = re.compile(r'score (\S+) (\S+) matches (-?\d+)\.\.(-?\d+)$')
_RE_C_GE = re.compile(r'score (\S+) (\S+) matches (-?\d+)\.\.$')
_RE_C_LE = re.compile(r'score (\S+) (\S+) matches \.\.(-?\d+)$')
_RE_C_EQ = re.compile(r'score (\S+) (\S+) matches (-?\d+)$')
_RE_C_CMP = re.compile(r'score (\S+) (\S+) ([<>=!]+) (\S+) (\S+)$')
_RE_C_DATA = re.compile(r'data storage (\S+) (.+)$')
_CMP = {'=': lambda a, b: a == b, '<': lambda a, b: a < b,
        '>': lambda a, b: a > b, '<=': lambda a, b: a <= b,
        '>=': lambda a, b: a >= b}
_CONDS: dict = {}
# pred -> (score name, N) for `score X o matches N` predicates.
_MATCHES_EQ: dict = {}


def _never(world):
    return False


def _compile_cond(cond: str):
    """cond_str -> pred(world) -> bool."""
    c = _CONDS.get(cond)
    if c is not None:
        return c
    c = _never
    # A condition on an UNSET score is false, so `unless` passes on it
    # (ExecuteCommand.checkScore: null score info -> false). Every pred
    # returns a real bool: callers compare with `is`.
    if cond.startswith('score '):
        m = _RE_C_RANGE.match(cond)
        if m:
            name, lo, hi = m.group(1), int(m.group(3)), int(m.group(4))

            def c(world):
                v = world.scores.get(name)
                return v is not None and lo <= v <= hi
        elif _RE_C_GE.match(cond):
            m = _RE_C_GE.match(cond)
            name, n = m.group(1), int(m.group(3))

            def c(world):
                v = world.scores.get(name)
                return v is not None and v >= n
        elif _RE_C_LE.match(cond):
            m = _RE_C_LE.match(cond)
            name, n = m.group(1), int(m.group(3))

            def c(world):
                v = world.scores.get(name)
                return v is not None and v <= n
        elif _RE_C_EQ.match(cond):
            m = _RE_C_EQ.match(cond)
            name, n = m.group(1), int(m.group(3))
            c = lambda world: world.scores.get(name) == n
            _MATCHES_EQ[c] = (name, n)
        elif _RE_C_CMP.match(cond):
            m = _RE_C_CMP.match(cond)
            f = _CMP.get(m.group(3))
            if f is not None:
                a, b = m.group(1), m.group(4)

                def c(world):
                    sc = world.scores
                    x, y = sc.get(a), sc.get(b)
                    return x is not None and y is not None and f(x, y)
    else:
        m = _RE_C_DATA.match(cond)
        if m:
            sid, path = m.group(1), m.group(2)
            c = lambda world: _check_data_exists(world, sid, path)
    _CONDS[cond] = c
    return c


def _eval_score_condition(world: World, cond: str) -> bool:
    return _compile_cond(cond)(world)


def _eval_condition(world: World, cond_str: str) -> bool:
    return _compile_cond(cond_str)(world)


# --- execute chains ---

_RE_X_STORE_RS = re.compile(r'store result score (\S+) (\S+) (.+)$')
_RE_X_STORE_SS = re.compile(r'store success score (\S+) (\S+) (.+)$')
_RE_X_STORE_RST = re.compile(r'store result storage (\S+) (.+?) int (-?\d+) (.+)$')
_RE_X_IF_M = re.compile(r'if (score \S+ \S+ matches \S+)( .+)?$')
_RE_X_UNLESS_M = re.compile(r'unless (score \S+ \S+ matches \S+)( .+)?$')
_RE_X_IF_CMP = re.compile(r'if (score \S+ \S+ [<>=!]+ \S+ \S+)( .+)?$')
_RE_X_UNLESS_CMP = re.compile(r'unless (score \S+ \S+ [<>=!]+ \S+ \S+)( .+)?$')
_RE_X_IF_DATA = re.compile(r'if (data storage \S+ \S+)( .+)?$')
_RE_X_UNLESS_DATA = re.compile(r'unless (data storage \S+ \S+)( .+)?$')


def _compile_execute(rest: str):
    """Op for an execute chain; `rest` is everything after 'execute '."""
    store_mode = None
    store_target = None

    m = _RE_X_STORE_RS.match(rest)
    if m:
        store_mode = 'result'
        store_target = ('score', m.group(1))
        rest = m.group(3)

    if store_mode is None:
        m = _RE_X_STORE_SS.match(rest)
        if m:
            store_mode = 'success'
            store_target = ('score', m.group(1))
            rest = m.group(3)

    if store_mode is None:
        m = _RE_X_STORE_RST.match(rest)
        if m:
            store_mode = 'result'
            store_target = ('storage', m.group(1), m.group(2), int(m.group(3)))
            rest = m.group(4)

    # Condition chain + terminal command (same scan as the original
    # interpreter, done once).
    conditions = []
    while rest:
        matched = False
        for regex, polarity in ((_RE_X_IF_M, True), (_RE_X_UNLESS_M, False),
                                (_RE_X_IF_CMP, True), (_RE_X_UNLESS_CMP, False),
                                (_RE_X_IF_DATA, True), (_RE_X_UNLESS_DATA, False)):
            m = regex.match(rest)
            if m:
                matched = True
                conditions.append((polarity, _compile_cond(m.group(1))))
                tail = (m.group(2) or '').strip()
                break
        if matched:
            if not tail:
                rest = ''
                break
            if tail.startswith('run '):
                rest = tail[4:]
                break
            rest = tail
            continue

        # Must be a 'run ...' at this point
        if rest.startswith('run '):
            rest = rest[4:]
        break

    inner = _compile_dispatch(rest) if rest else None
    conds = tuple(conditions)
    # Vanilla (decompiled 26.3 BuildContexts + Brigadier ContextChain):
    # * without `run`, the LAST condition is the executable (passes with
    #   result 1, else throws); the conditions before it are gates;
    # * a failing gate yields no sources: nothing runs, no store fires
    #   (`_NOT_FIRED`, propagated through nested `run execute …`);
    # * an executable that throws reports (false, 0) to every store, then
    #   the failure propagates (_CommandFailed) to enclosing chains.
    terminal = inner is None
    if terminal and not conds:
        return _noop                     # `execute store …` alone: incomplete
    gates = conds[:-1] if terminal else conds
    last = conds[-1] if terminal else None

    if store_mode is None:
        if terminal:
            last_want, last_pred = last

            def op(world, depth, macros):
                for want, pred in gates:
                    if pred(world) is not want:
                        return _NOT_FIRED
                if last_pred(world) is not last_want:
                    raise _CommandFailed()
                return 1
            return op
        if len(gates) == 1:
            want, pred = gates[0]
            eq = _MATCHES_EQ.get(pred)
            if eq is not None:
                # `execute if|unless score X o matches N run …`: the bulk
                # of guarded lines; test the score inline (an unset score
                # is None: `if` fails, `unless` passes, as in vanilla).
                name, n = eq
                if want:
                    def op(world, depth, macros):
                        if world.scores.get(name) == n:
                            return inner(world, depth, macros)
                        return _NOT_FIRED
                else:
                    def op(world, depth, macros):
                        if world.scores.get(name) != n:
                            return inner(world, depth, macros)
                        return _NOT_FIRED
                return op

            def op(world, depth, macros):
                if pred(world) is not want:
                    return _NOT_FIRED
                return inner(world, depth, macros)
            return op

        def op(world, depth, macros):
            for want, pred in gates:
                if pred(world) is not want:
                    return _NOT_FIRED
            return inner(world, depth, macros)
        return op

    if store_target[0] == 'score':
        target = store_target[1]

        def store(world, v):
            world.scores[target] = v
    else:
        def store(world, v):
            _store_value(world, store_mode, store_target, v)
    success_mode = store_mode == 'success'

    def op(world, depth, macros):
        for want, pred in gates:
            if pred(world) is not want:
                return _NOT_FIRED
        if terminal:
            if last[1](world) is not last[0]:
                store(world, 0)
                raise _CommandFailed()
            r = 1
        else:
            try:
                r = inner(world, depth, macros)
            except _CommandFailed:
                store(world, 0)
                raise
            if r is _NOT_FIRED:
                return _NOT_FIRED
            if r is None:
                r = 0
        store(world, 1 if success_mode else r)
        return r
    return op


# --- command quota (maxCommandChainLength) shape of a line ---

# Terminal kinds: costs 1 / a function call (the callee charges 1) /
# `return <n>` (free) / `return run <cmd>` (costs 1; ends the function).
_T_CMD, _T_CALL, _T_RET, _T_RETRUN = 0, 1, 2, 3
_RE_RET_VAL = re.compile(r'return -?\d+$')
_X_STORES = (_RE_X_STORE_RS, _RE_X_STORE_SS, _RE_X_STORE_RST)
_X_CONDS = ((_RE_X_IF_M, True), (_RE_X_UNLESS_M, False),
            (_RE_X_IF_CMP, True), (_RE_X_UNLESS_CMP, False),
            (_RE_X_IF_DATA, True), (_RE_X_UNLESS_DATA, False))
_SHAPES: dict = {}


def _cost_shape(text: str) -> tuple:
    """(stages, terminal kind, gates) of a command line (no leading `$`)
    as vanilla's command quota sees it: [stages] execute subcommands
    charged unconditionally, the terminal's kind, and the gates
    ((polarity, pred) pairs) that must all pass for the terminal to be
    reached. Parses the same forms _compile_execute does."""
    shape = _SHAPES.get(text)
    if shape is not None:
        return shape
    orig = text
    stages = 0
    gates: list = []
    kind = None
    retrun = False
    while kind is None:
        if text.startswith('return run '):
            text = text[11:]
            retrun = True
            continue
        if not text.startswith('execute '):
            break
        rest = text[8:]
        conds = []
        while rest:
            for rx in _X_STORES:
                m = rx.match(rest)
                if m:
                    stages += 1
                    rest = m.group(m.lastindex)
                    break
            else:
                break
        tail = None
        while rest:
            for rx, pol in _X_CONDS:
                m = rx.match(rest)
                if m:
                    conds.append((pol, _compile_cond(m.group(1))))
                    tail = (m.group(2) or '').strip()
                    break
            else:
                break
            if not tail:
                rest = ''
                break
            if tail.startswith('run '):
                rest = tail[4:]
                break
            rest = tail
        if not rest:
            # No `run`: the last condition is the terminal command.
            if conds:
                stages += len(conds) - 1
                gates.extend(conds[:-1])
            kind = _T_CMD
            break
        stages += len(conds)
        gates.extend(conds)
        if rest.startswith('run '):
            rest = rest[4:]
        text = rest
    if kind is None:
        kind = (_T_RET if _RE_RET_VAL.match(text)
                else _T_CALL if text.startswith('function ')
                else _T_RETRUN if retrun
                else _T_CMD)
    shape = (stages, kind, tuple(gates))
    _SHAPES[orig] = shape
    return shape


def _gates_pass(world: World, gates: tuple) -> bool:
    for want, pred in gates:
        if pred(world) is not want:
            return False
    return True


def would_overrun(world: World, line: str) -> bool:
    """True if running function line [line] now would hit the chain limit
    (the debugger stops before such a line)."""
    limit = world.chain_limit
    if limit is None:
        return False
    stages, kind, gates = _cost_shape(line[1:] if line.startswith('$')
                                      else line)
    n = world.chain_count + stages
    if n > limit:
        return True
    if not _gates_pass(world, gates):
        return False
    return n + (kind != _T_RET) > limit


def _overrun(world: World, line: str):
    world.chain_count = world.chain_limit
    world.chain_overrun = True
    raise _ChainLimit(line)


def _run_costed(world: World, line: str, op, stages: int, kind: int,
                gates: tuple, depth: int, macros: dict | None):
    """Run a function line that is not a plain command, charging the
    quota as vanilla does (see the maxCommandChainLength notes above)."""
    limit = world.chain_limit
    if stages:
        if limit is not None and world.chain_count + stages > limit:
            _overrun(world, line)
        world.chain_count += stages
    if kind == _T_CALL:
        return op(world, depth, macros)   # the callee charges its call
    if limit is not None and world.chain_count >= limit \
            and _gates_pass(world, gates):
        _overrun(world, line)
    if kind == _T_RET:
        return op(world, depth, macros)
    try:
        r = op(world, depth, macros)
    except (_CommandFailed, _ReturnFromFunction):
        world.chain_count += 1
        raise
    if r is not _NOT_FIRED:
        world.chain_count += 1
    return r


def _charge_call(world: World, name: str) -> None:
    """A function invocation costs 1 (checked before its first line)."""
    if world.chain_limit is not None \
            and world.chain_count >= world.chain_limit:
        _overrun(world, f"function mcaml:{name}")
    world.chain_count += 1


# --- line dispatch ---

_OPS: dict = {}


def _compile_dispatch(text: str):
    """Op for a command with no leading `$`: an execute chain or a plain
    command. Cached by text."""
    op = _OPS.get(text)
    if op is None:
        op = (_compile_execute(text[8:]) if text.startswith('execute ')
              else _compile_plain(text))
        _OPS[text] = op
    return op


def _compile_line(line: str):
    """Op equivalent to executing [line] as a function line: a leading `$`
    marks a macro line, substituted from the call's macros at run time
    (or just dropped when the call has none)."""
    if not line.startswith('$'):
        return _compile_dispatch(line)
    static = _compile_dispatch(line[1:])

    def op(world, depth, macros):
        if macros:
            return _compile_dispatch(_apply_macros(line, macros))(
                world, depth, macros)
        return static(world, depth, macros)
    return op


def _exec_line(world: World, line: str, depth: int, macros: dict | None = None) -> int | None:
    """Execute a single line (kept for callers of the old interpreter)."""
    try:
        r = _compile_line(line)(world, depth, macros)
    except _CommandFailed:
        return None
    return None if r is _NOT_FIRED else r


# --- function files ---

_MARKER_RE = re.compile(r'#\s*(.+):(\d+)$')

# path -> ((mtime_ns, size), [(text, marker, op, is_macro)]). Revalidated
# by stat once per top-level run (files can't change mid-run), so a
# recompiled output directory is picked up in long-lived processes.
_FUNCS: dict[str, tuple] = {}
# (DIR, name) -> entries already validated during the current top-level run.
_FRESH: dict[tuple, list] = {}


def _function(name: str, fresh_ok: bool = True) -> list:
    hit = _FRESH.get((DIR, name)) if fresh_ok else None
    if hit is not None:
        return hit
    path = os.path.join(DIR, f"{name}.mcfunction")
    st = os.stat(path)
    key = (st.st_mtime_ns, st.st_size)
    hit = _FUNCS.get(path)
    if hit is not None and hit[0] == key:
        _FRESH[(DIR, name)] = hit[1]
        return hit[1]
    with open(path) as f:
        raw = f.read().splitlines()
    entries = []
    pending = None
    for l in raw:
        l = l.strip()
        if not l:
            continue
        if l.startswith('#'):
            m = _MARKER_RE.match(l)
            if m:
                pending = (m.group(1), int(m.group(2)))
            continue
        is_macro = l.startswith('$')
        # Static op: the line as run without macros (`$` dropped).
        op = _compile_dispatch(l[1:] if is_macro else l)
        entries.append((l, pending, op, is_macro)
                       + _cost_shape(l[1:] if is_macro else l))
        pending = None
    _FUNCS[path] = (key, entries)
    _FRESH[(DIR, name)] = entries
    return entries


def load_annotated(name: str) -> list[tuple[str, tuple[str, int] | None]]:
    """Like load(), but pairs each command with the `# file:line` marker
    directly above it (None when the previous kept line was a command)."""
    return [(e[0], e[1]) for e in _function(name, fresh_ok=False)]


def _run_traced(world: World, name: str, depth: int,
                macros: dict | None) -> None:
    tr = TRACE
    entries = _function(name)
    _charge_call(world, name)
    tr.enter(world, name, depth)
    try:
        for idx, (line, marker, op, is_macro, stages, kind, gates) \
                in enumerate(entries):
            if is_macro and macros:
                line = _apply_macros(line, macros)
                op = _compile_line(line)
            tr.line(world, name, idx, line, marker, depth)
            try:
                if stages or kind:
                    _run_costed(world, line, op, stages, kind, gates,
                                depth, macros)
                else:
                    _count(world, line)
                    op(world, depth, macros)
            except _CommandFailed:
                pass                # vanilla logs the error, runs on
    except _ReturnFromFunction:
        pass
    except _ChainLimit as e:
        e.stack.append(name)
        raise
    finally:
        tr.exit(world, name, depth)


def _count(world: World, line: str) -> None:
    """Charge a plain command (cost 1)."""
    world.chain_count += 1
    if world.chain_limit is not None and world.chain_count > world.chain_limit:
        world.chain_count -= 1          # the dropped command never ran
        world.chain_overrun = True
        raise _ChainLimit(line)


def run_function(world: World, name: str, depth: int = 0,
                 macros: dict | None = None) -> None:
    if depth == 0:
        # A top-level run is a fresh command chain (and re-checks files).
        _FRESH.clear()
        world.chain_count = 0
        world.chain_overrun = False
        try:
            _run_body(world, name, depth, macros)
        except _ChainLimit as e:
            stack = list(reversed(e.stack)) or [name]   # outermost first
            world.chain_aborts.append(
                {"function": name, "at": stack[-1], "stack": stack,
                 "command": e.command, "limit": world.chain_limit})
            print(f"sim: maxCommandChainLength {world.chain_limit} exceeded "
                  f"running mcaml:{name} (in {stack[-1]}, before: "
                  f"{e.command}); rest of the chain dropped, as vanilla "
                  f"does", file=sys.stderr)
        return
    _run_body(world, name, depth, macros)


def _run_body(world: World, name: str, depth: int,
              macros: dict | None) -> None:
    if TRACE is not None:
        _run_traced(world, name, depth, macros)
        return
    entries = _function(name)
    limit = world.chain_limit
    _charge_call(world, name)
    try:
        for line, _marker, op, is_macro, stages, kind, gates in entries:
            if is_macro and macros:
                line = _apply_macros(line, macros)
                op = _compile_line(line)
            try:
                if kind == _T_CALL:
                    # The callee charges its invocation.
                    if stages:
                        c = world.chain_count + stages
                        if limit is not None and c > limit:
                            _overrun(world, line)
                        world.chain_count = c
                    op(world, depth, macros)
                    continue
                if kind:
                    _run_costed(world, line, op, stages, kind, gates,
                                depth, macros)
                    continue
                if stages:
                    # Guarded command: the subcommands, then 1 for the
                    # terminal if reached. Near the limit, the exact path.
                    c = world.chain_count + stages
                    if limit is not None and c >= limit:
                        _run_costed(world, line, op, stages, kind, gates,
                                    depth, macros)
                        continue
                    world.chain_count = c
                    try:
                        if op(world, depth, macros) is not _NOT_FIRED:
                            world.chain_count = c + 1
                    except _CommandFailed:
                        world.chain_count = c + 1
                        raise
                    continue
                world.chain_count += 1
                if limit is not None and world.chain_count > limit:
                    world.chain_count -= 1  # the dropped command never ran
                    world.chain_overrun = True
                    raise _ChainLimit(line)
                op(world, depth, macros)
            except _CommandFailed:
                pass                # vanilla logs the error, runs on
    except _ReturnFromFunction:
        return
    except _ChainLimit as e:
        e.stack.append(name)
        raise
