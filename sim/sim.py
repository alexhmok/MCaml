"""Minecraft command simulator for MCaml-compiled .mcfunction files.

Simulates the subset of Minecraft commands that the MCaml compiler emits:
scoreboard operations, NBT storage, function dispatch, execute chains,
macro substitution, tick_guard return, and frame-stack save/restore.
"""
from __future__ import annotations

import copy
import decimal
import math
import os
import re
import sys
import unicodedata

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
    """`return …` ends the function. [result] becomes World.fn_result:
    (success, value), or None for a `return run function …` whose call
    could not start (measured: the caller's `store` then fires nothing)."""

    def __init__(self, result: tuple | None = (True, 0)):
        self.result = result


class _CommandFailed(Exception):
    """A command that THROWS in vanilla (`/=` or `%=` by zero, a failing
    terminal `execute if`, `scoreboard players get` on an unset score,
    `data get` of a path that selects nothing, `kill` of no entity, …).
    Its `execute store` callback receives (success=false, result=0) and
    the function goes on with the next line. Semantics follow the
    decompiled 26.3 server (verify/README.md, "Validation against the
    decompiled server") and measurements on it
    (verify/tests/sim_semantics/)."""


class _CallFailed(_CommandFailed):
    """A `function` call that cannot start: the function does not exist
    (vanilla resolves the name when the command runs), `with storage` names a path
    that is not exactly one compound, the compound lacks a key one of the
    callee's `$(key)` holes uses, or a macro function is called without
    `with`. Nothing of the callee runs and its invocation costs nothing
    against maxCommandChainLength (measured on the 26.3 server)."""


class _Unparsable(Exception):
    """Compiling a command vanilla rejects. In a file: the whole file does
    not load. In a macro line, once substituted: the call does not start.
    Raised only where the sim is sure (SNBT, NBT paths, text components,
    `scoreboard players set|add|remove` amounts); a command it merely does
    not model stays a no-op."""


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
# A forking `execute as/at …` chain (see "execute chains with forks"
# below) charges each subcommand once and each terminal run 1; a call
# that cannot start (missing function, missing macro arguments) costs 0.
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


class Entity:
    """A simulated entity: what selectors, `execute as/at`, `summon`,
    `kill` and `tag` see. The sim has no other entity state (no NBT,
    motion, health, passengers, rotation, dimension, scores)."""
    __slots__ = ("type", "tags", "pos", "name")

    def __init__(self, type: str = "minecraft:marker", tags=(),
                 pos=(0.0, 0.0, 0.0), name: str | None = None):
        self.type = type if ":" in type else "minecraft:" + type
        self.tags: list[str] = list(tags)
        self.pos = tuple(float(c) for c in pos)
        self.name = name

    def __repr__(self):
        return (f"Entity({self.type!r}, tags={self.tags!r}, pos={self.pos!r}"
                + (f", name={self.name!r}" if self.name else "") + ")")


class World:
    def __init__(self, chain_limit: int | None | str = "default",
                 entities=None):
        # Commands allowed per top-level run (None = unlimited).
        self.chain_limit: int | None = (
            _default_chain_limit() if chain_limit == "default" else chain_limit)
        # Commands counted in the current/last top-level run.
        self.chain_count: int = 0
        # `time query gametime`. The sim has no clock: each top-level run
        # (a fresh command chain) is modelled as starting a new game tick.
        self.gametime: int = 0
        # Call depth of the running execute chain, for `if function`.
        self.cur_depth: int = 0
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
        # Text of every `tellraw` that ran, whatever its target and even
        # though nobody is online (the command itself still fails then).
        # Components the sim does not model show as `<kind:argument>`.
        self.chat: list[str] = []
        # `schedule function mcaml:<f> ...` targets, in execution order.
        # The sim does not run them (schedule is a no-op); drivers that
        # emulate ticks (sim/debug.py) may.
        self.scheduled: list[str] = []
        # Entities in the world, in vanilla's `@e` iteration order (spawn
        # order). Empty by default, like the headless test server's flat
        # world with mob spawning off: `execute as @e…` then runs nothing.
        # `summon` appends, `kill` removes; tests may preload any set.
        self.entities: list[Entity] = list(entities or ())
        # Execution context of the running command: the executing entity
        # (`@s`; None for the server/console source a top-level run, a
        # load tag or `schedule` uses) and the position (`~ ~ ~`, origin
        # of `distance=`/`sort=nearest`). `execute as/at/positioned…`
        # rebind them per fork; function calls inherit them.
        self.executor: Entity | None = None
        self.position: tuple = (0.0, 0.0, 0.0)
        # Result of the function call that returned last: None if it ran
        # off its end (an `execute store … run function` then stores
        # nothing), else (success, value) from `return <n>` / `return
        # fail` / `return run <cmd>`.
        self.fn_result: tuple | None = None

    def summon(self, type: str = "minecraft:marker", pos=(0.0, 0.0, 0.0),
               tags=(), name: str | None = None) -> Entity:
        e = Entity(type, tags, pos, name)
        self.entities.append(e)
        return e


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


# --- NBT storage -----------------------------------------------------------
# Values: int / float / str / list / dict (NBT's numeric types collapse to
# int or float; no byte/short/long distinction). Paths follow vanilla's
# NbtPathArgument (decompiled 26.3, measured on the server 2026-12-08:
# verify/tests/sim_semantics/s_*):
#   * a path is nodes `key` or `"key"`, `[n]` (negative counts from the
#     end), `[]` (every element), `[{…}]` (elements matching a filter),
#     `key{…}` (the value if it matches) and a leading `{…}` (the root if it
#     matches); anything else does not parse (t_n_path*);
#   * READS (`data get`, `if data`, `with storage`, `set from`) never
#     create anything; an out-of-range index or a missing key matches
#     nothing, so `data get` FAILS (its `store` callback gets 0);
#   * WRITES (`data modify … set`, `execute store … storage`) create
#     missing compound children on the way (as the container the next
#     node needs: `{}` before a key, `[]` before an index), but never
#     list elements: a write to `arr[5]` of a 2-element list (or to
#     `nope[0]`) changes nothing — though `nope: []` is left created. A
#     filter that matches no element appends a copy of itself (t_n_write*).
# Strings are Java's: sequences of UTF-16 units, so that length and `set
# string` count as vanilla does. A character above U+FFFF is two units
# (_u16, applied to every file when it is loaded); `text` turns a string
# back into an ordinary Python one, as World.say and World.chat hold.
_KEY, _IDX, _ALL, _ELEM, _KEYIF, _ROOTIF = 0, 1, 2, 3, 4, 5
_MISSING = object()
_PATHS: dict = {}


def _storage_root(world: World, sid: str) -> dict:
    if sid not in world.storage:
        world.storage[sid] = {}
    return world.storage[sid]


def _parse_path(path: str):
    """NBT path -> tuple of (kind, arg) nodes, or None if unsupported."""
    nodes = _PATHS.get(path, _MISSING)
    if nodes is not _MISSING:
        return nodes
    try:
        nodes = tuple(_path_nodes(path))
    except _Unparsable:
        nodes = None
    _PATHS[path] = nodes
    return nodes


_RE_INDEX = re.compile(r'\[(-?[0-9]+)\]')
_RE_NAME = re.compile(r'[^ "\'\[\].{}]+')


def _path_nodes(path: str) -> list:
    out = []
    i, n = 0, len(path)
    if n == 0:
        raise _Unparsable(path)
    while i < n:
        c = path[i]
        if c == '[':
            m = _RE_INDEX.match(path, i)
            if m:
                out.append((_IDX, int(m.group(1))))
                i = m.end()
            elif path.startswith('[]', i):
                out.append((_ALL, None))
                i += 2
            else:
                if not path.startswith('[{', i):
                    raise _Unparsable(path)
                v, i = _snbt_compound(path, i + 1)
                if not path.startswith(']', i):
                    raise _Unparsable(path)
                i += 1
                out.append((_ELEM, v))
        elif c == '{':
            if out:
                raise _Unparsable(path)
            v, i = _snbt_compound(path, i)
            out.append((_ROOTIF, v))
        else:
            if c in '"\'':
                key, i = _snbt_quoted(path, i)
                if not key:
                    raise _Unparsable(path)
            else:
                m = _RE_NAME.match(path, i)
                if not m:
                    raise _Unparsable(path)
                key, i = m.group(), m.end()
            if path.startswith('{', i):
                v, i = _snbt_compound(path, i)
                out.append((_KEYIF, (key, v)))
            else:
                out.append((_KEY, key))
        if i < n and path[i] not in '[{':
            if path[i] != '.':
                raise _Unparsable(path)
            i += 1              # a trailing dot is accepted, as in vanilla
    return out


def _nodes(path: str) -> tuple:
    """The nodes of a path in a command; _Unparsable if it has none."""
    nodes = _parse_path(path)
    if nodes is None:
        raise _Unparsable(path)
    return nodes


def _nbt_matches(want, t) -> bool:
    """Whether [t] matches the filter [want]: a compound needs the filter's
    keys, a list needs each of its elements somewhere (an empty one: an
    empty list), anything else must be equal."""
    if type(want) is dict:
        return type(t) is dict and all(
            k in t and _nbt_matches(v, t[k]) for k, v in want.items())
    if type(want) is list:
        if type(t) is not list:
            return False
        if not want:
            return not t
        return all(any(_nbt_matches(w, x) for x in t) for w in want)
    return _nbt_same(want, t)


def _nbt_step(cur: list, kind: int, arg) -> list:
    nxt = []
    for t in cur:
        if kind == _KEY:
            if type(t) is dict and arg in t:
                nxt.append(t[arg])
        elif kind == _KEYIF:
            if type(t) is dict and arg[0] in t \
                    and _nbt_matches(arg[1], t[arg[0]]):
                nxt.append(t[arg[0]])
        elif kind == _ROOTIF:
            if _nbt_matches(arg, t):
                nxt.append(t)
        elif type(t) is list:
            if kind == _IDX:
                j = arg if arg >= 0 else len(t) + arg
                if 0 <= j < len(t):
                    nxt.append(t[j])
            elif kind == _ELEM:
                nxt.extend(x for x in t if _nbt_matches(arg, x))
            else:
                nxt.extend(t)
    return nxt


def _nbt_match(root, nodes) -> list:
    """Every value [nodes] selects in [root] (a read: creates nothing)."""
    cur = [root]
    for kind, arg in nodes:
        cur = _nbt_step(cur, kind, arg)
        if not cur:
            break
    return cur


def _plain(nodes) -> bool:
    """Only keys and indices: selects one place at most."""
    return all(k <= _IDX for k, _ in nodes)


def _walk(t, nodes):
    """The value a _plain path selects in [t], or _MISSING."""
    for kind, arg in nodes:
        if kind == _KEY:
            if type(t) is not dict:
                return _MISSING
            t = t.get(arg, _MISSING)
            if t is _MISSING:
                return _MISSING
        else:
            if type(t) is not list:
                return _MISSING
            n = len(t)
            j = arg if arg >= 0 else n + arg
            if j < 0 or j >= n:
                return _MISSING
            t = t[j]
    return t


_GETTERS: dict = {}


def _getter(path: str):
    """fn(root) -> the single value [path] selects, or _MISSING (none,
    several, or an unsupported path). Cached by path."""
    g = _GETTERS.get(path)
    if g is None:
        nodes = _parse_path(path)
        if nodes is None:
            g = lambda root: _MISSING
        elif _plain(nodes):
            g = lambda root: _walk(root, nodes)
        else:
            def g(root):
                m = _nbt_match(root, nodes)
                return m[0] if len(m) == 1 else _MISSING
        _GETTERS[path] = g
    return g


def _nbt_container(kind):
    """What vanilla creates to hold a node of [kind]."""
    return [] if kind in (_IDX, _ALL, _ELEM) else {}


def _nbt_create(cur: list, kind: int, arg, new) -> list:
    """_nbt_step for a write: `key{…}` creates a missing key and `[{…}]` a
    missing element as a copy of the filter, `[]` fills an empty list."""
    for t in cur:
        if kind == _KEYIF:
            if type(t) is dict and arg[0] not in t:
                t[arg[0]] = _nbt_copy(arg[1])
        elif type(t) is list:
            if kind == _ELEM:
                if not any(_nbt_matches(arg, x) for x in t):
                    t.append(_nbt_copy(arg))
            elif kind == _ALL and not t:
                t.append(new())
    return _nbt_step(cur, kind, arg)


def _nbt_parents(root, nodes) -> list:
    """Containers the LAST node of [nodes] applies to, creating missing
    compound children on the way (vanilla getOrCreateParents)."""
    cur = [root]
    last = len(nodes) - 1
    for i in range(last):
        kind, arg = nodes[i]
        if kind == _KEY:
            nxt = []
            for t in cur:
                if type(t) is dict:
                    v = t.get(arg, _MISSING)
                    if v is _MISSING:
                        v = _nbt_container(nodes[i + 1][0])
                        t[arg] = v
                    nxt.append(v)
            cur = nxt
        else:
            cur = _nbt_create(cur, kind, arg,
                              lambda: _nbt_container(nodes[i + 1][0]))
        if not cur:
            break
    return cur


def _nbt_same(a, b) -> bool:
    return type(a) is type(b) and a == b


def _nbt_copy(v):
    if type(v) is list:
        return [_nbt_copy(x) for x in v]
    if type(v) is dict:
        return {k: _nbt_copy(x) for k, x in v.items()}
    return v


def _nbt_set1(root, nodes, value) -> int:
    """_nbt_set for a _plain path."""
    t = root
    last = len(nodes) - 1
    for i in range(last):
        kind, arg = nodes[i]
        if kind == _KEY:
            if type(t) is not dict:
                return 0
            v = t.get(arg, _MISSING)
            if v is _MISSING:
                v = t[arg] = {} if nodes[i + 1][0] == _KEY else []
            t = v
        else:
            if type(t) is not list:
                return 0
            n = len(t)
            j = arg if arg >= 0 else n + arg
            if j < 0 or j >= n:
                return 0
            t = t[j]
    kind, arg = nodes[last]
    if kind == _KEY:
        if type(t) is not dict or _nbt_same(t.get(arg, _MISSING), value):
            return 0
        t[arg] = value
        return 1
    if type(t) is not list:
        return 0
    n = len(t)
    j = arg if arg >= 0 else n + arg
    if j < 0 or j >= n or _nbt_same(t[j], value):
        return 0
    t[j] = value
    return 1


def _setter(nodes):
    """The set function for [nodes]: _nbt_set1 if they are _plain."""
    return _nbt_set1 if _plain(nodes) else _nbt_set


def _nbt_set(root, nodes, value) -> int:
    """Write [value] at every place [nodes] selects; the number of values
    that changed (vanilla `data modify … set` fails when it is 0)."""
    kind, arg = nodes[-1]
    if len(nodes) == 1 and kind == _KEY:          # the common `x set …`
        if type(root) is dict and not _nbt_same(root.get(arg, _MISSING),
                                                value):
            root[arg] = value
            return 1
        return 0
    n = 0
    for p in _nbt_parents(root, nodes):
        if kind == _KEY:
            if type(p) is dict and not _nbt_same(p.get(arg, _MISSING), value):
                p[arg] = _nbt_copy(value) if n else value
                n += 1
        elif kind == _KEYIF:
            if type(p) is dict and arg[0] in p \
                    and _nbt_matches(arg[1], p[arg[0]]) \
                    and not _nbt_same(p[arg[0]], value):
                p[arg[0]] = _nbt_copy(value) if n else value
                n += 1
        elif type(p) is list:
            if kind == _IDX:
                j = arg if arg >= 0 else len(p) + arg
                idxs = (j,) if 0 <= j < len(p) else ()
            elif not p:
                p.append(_nbt_copy(value) if n else value)
                n += 1
                continue
            elif kind == _ELEM:
                idxs = [j for j, x in enumerate(p) if _nbt_matches(arg, x)]
            else:
                idxs = range(len(p))
            for j in idxs:
                if not _nbt_same(p[j], value):
                    p[j] = _nbt_copy(value) if n else value
                    n += 1
    return n


def _nbt_append(root, nodes, new) -> int:
    """`data modify … append`: the target (created as `[]` when a missing
    compound child) must be a list; the number of lists appended to.
    [new] gives fresh copies of the values to append."""
    kind, arg = nodes[-1]
    targets = []
    for p in _nbt_parents(root, nodes):
        if kind == _KEY:
            if type(p) is dict:
                t = p.get(arg, _MISSING)
                if t is _MISSING:
                    t = p[arg] = []
                targets.append(t)
        else:
            targets.extend(_nbt_create([p], kind, arg, list))
    n = 0
    for t in targets:
        if type(t) is list:
            t.extend(new())
            n += 1
    return n


def _nbt_remove(root, nodes) -> int:
    kind, arg = nodes[-1]
    n = 0
    for p in _nbt_match(root, nodes[:-1]):
        if kind == _KEY:
            if type(p) is dict and arg in p:
                del p[arg]
                n += 1
        elif kind == _KEYIF:
            if type(p) is dict and arg[0] in p \
                    and _nbt_matches(arg[1], p[arg[0]]):
                del p[arg[0]]
                n += 1
        elif type(p) is list:
            if kind == _IDX:
                j = arg if arg >= 0 else len(p) + arg
                if 0 <= j < len(p):
                    p.pop(j)
                    n += 1
            elif kind == _ELEM:
                keep = [x for x in p if not _nbt_matches(arg, x)]
                n += len(p) - len(keep)
                p[:] = keep
            else:
                n += len(p)
                p.clear()
    return n


_INT_MIN, _INT_MAX = -2**31, 2**31 - 1


def _d2i(d: float) -> int:
    """Java `(int)` of a double: truncate toward zero, saturate, NaN -> 0."""
    if d != d:
        return 0
    if d >= _INT_MAX:
        return _INT_MAX
    if d <= _INT_MIN:
        return _INT_MIN
    return int(d)


def _floor_sat(d: float) -> int:
    """Mth.floor: (int) Math.floor(d), saturating."""
    if d != d:
        return 0
    if d >= _INT_MAX:
        return _INT_MAX
    if d <= _INT_MIN:
        return _INT_MIN
    return int(d // 1)


def _single(world: World, sid: str, path: str):
    """The one value [path] selects (vanilla getSingleTag), else
    _MISSING (no match, more than one, or an unsupported path)."""
    return _getter(path)(_storage_root(world, sid))


def storage_get(world: World, sid: str, path: str):
    """The value at [path] (None when it selects nothing or several)."""
    v = _single(world, sid, path)
    return None if v is _MISSING else v


def storage_set_value(world: World, sid: str, path: str, value) -> None:
    nodes = _parse_path(path)
    if nodes is not None:
        _nbt_set(_storage_root(world, sid), nodes, value)


def storage_set_scalar(world: World, sid: str, path: str, value: int) -> None:
    storage_set_value(world, sid, path, value)


# --- SNBT (26.3's grammar; every form measured in t_n_snbt*) -------------

def _u16(s: str) -> str:
    """[s] as UTF-16 units, one character each."""
    if s.isascii() or max(s) <= '\uffff':
        return s
    b = s.encode('utf-16-le', 'surrogatepass')
    return ''.join(chr(b[i] | b[i + 1] << 8) for i in range(0, len(b), 2))


_RE_SURROGATE = re.compile('[\ud800-\udfff]')


def text(s: str) -> str:
    """A sim string as an ordinary Python string (surrogate pairs joined;
    half of one stays as it is)."""
    if s.isascii() or not _RE_SURROGATE.search(s):
        return s
    return s.encode('utf-16-le', 'surrogatepass').decode(
        'utf-16-le', 'surrogatepass')


_RE_SPACE = re.compile(r'\s*', re.A)
_RE_PLAIN_INT = re.compile(r'-?(?:0|[1-9][0-9]{0,8})\Z')
_DIGITS = '[0-9](?:[0-9_]*[0-9])?'
_EXP = '[eE][+-]?' + _DIGITS
_RE_FLOAT = re.compile(
    rf'([+-]?)\s*({_DIGITS}\.(?:{_DIGITS})?(?:{_EXP})?|\.{_DIGITS}(?:{_EXP})?'
    rf'|{_DIGITS}{_EXP}|{_DIGITS}(?=[fFdD]))[fFdD]?', re.A)
_RE_INTEGER = re.compile(
    r'([+-]?)\s*(?:0[xX]([0-9a-fA-F](?:[0-9a-fA-F_]*[0-9a-fA-F])?)'
    r'|0[bB]([01](?:[01_]*[01])?)|(0|[1-9](?:[0-9_]*[0-9])?))'
    r'([uUsS]?[bBsSiIlL])?', re.A)
_RE_WORD = re.compile(r'[A-Za-z0-9._+-]+')
_INT_BITS = {'b': 8, 's': 16, 'i': 32, 'l': 64}
_ESCAPES = {'b': '\b', 's': ' ', 't': '\t', 'n': '\n', 'f': '\f', 'r': '\r',
            '\\': '\\', "'": "'", '"': '"'}
_HEX_ESCAPES = {'x': 2, 'u': 4, 'U': 8}


def _snbt_quoted(s: str, i: int):
    """(contents, end) of the quoted string starting at s[i]."""
    quote = s[i]
    j = s.find(quote, i + 1)
    if j >= 0 and s.find('\\', i, j) < 0:
        return s[i + 1:j], j + 1
    out = []
    i += 1
    n = len(s)
    while i < n:
        c = s[i]
        if c == quote:
            return ''.join(out), i + 1
        i += 1
        if c != '\\':
            out.append(c)
            continue
        e = s[i:i + 1]
        i += 1
        if e in _HEX_ESCAPES:
            k = _HEX_ESCAPES[e]
            h = s[i:i + k]
            if len(h) != k or not re.fullmatch('[0-9a-fA-F]+', h) \
                    or int(h, 16) > 0x10ffff:
                raise _Unparsable(s)
            out.append(_u16(chr(int(h, 16))))
            i += k
        elif e == 'N':
            j = s.find('}', i)
            try:
                out.append(_u16(unicodedata.lookup(s[i + 1:j])))
            except KeyError:
                raise _Unparsable(s) from None
            if s[i:i + 1] != '{' or j < 0:
                raise _Unparsable(s)
            i = j + 1
        elif e and e in _ESCAPES:
            out.append(_ESCAPES[e])
        else:
            raise _Unparsable(s)
    raise _Unparsable(s)


def _snbt_ws(s: str, i: int) -> int:
    return _RE_SPACE.match(s, i).end()


def _snbt_items(s: str, i: int, close: str, item):
    """`item , item … ,? close` from s[i] on; the end."""
    while True:
        i = _snbt_ws(s, i)
        if s.startswith(close, i):
            return i + 1
        i = _snbt_ws(s, item(i))
        if s.startswith(',', i):
            i += 1
        elif not s.startswith(close, i):
            raise _Unparsable(s)


def _snbt_compound(s: str, i: int):
    if not s.startswith('{', i):
        raise _Unparsable(s)
    out = {}

    def item(i):
        if s[i:i + 1] in ('"', "'"):
            k, i = _snbt_quoted(s, i)
        else:
            m = _RE_WORD.match(s, i)
            if not m:
                raise _Unparsable(s)
            k, i = m.group(), m.end()
        i = _snbt_ws(s, i)
        if not k or not s.startswith(':', i):
            raise _Unparsable(s)
        out[k], i = _snbt_value(s, i + 1)
        return i
    return out, _snbt_items(s, i + 1, '}', item)


def _snbt_value(s: str, i: int):
    """(value, end) of the SNBT value at s[i], leading space skipped."""
    i = _snbt_ws(s, i)
    c = s[i:i + 1]
    if not c:
        raise _Unparsable(s)
    if c in '"\'':
        return _snbt_quoted(s, i)
    if c == '{':
        return _snbt_compound(s, i)
    if c == '[':
        out = []
        array = re.compile(r'\s*([BIL])\s*;', re.A).match(s, i + 1)

        def item(i):
            v, i = _snbt_value(s, i)
            if array and type(v) is not int:
                raise _Unparsable(s)
            out.append(v)
            return i
        return out, _snbt_items(s, array.end() if array else i + 1, ']', item)
    if c in '+-.0123456789':
        m = _RE_FLOAT.match(s, i)
        if m:
            v = 0.0 + float((m.group(1) + m.group(2)).replace('_', ''))
            if math.isinf(v):
                raise _Unparsable(s)
        else:
            m = _RE_INTEGER.match(s, i)
            if not m:
                raise _Unparsable(s)
            sign, hx, bn, dec, suf = m.groups()
            v = (int(hx, 16) if hx else int(bn, 2) if bn else int(dec))
            if sign == '-':
                v = -v
            suf = (suf or 'i').lower()
            bits = _INT_BITS[suf[-1]]
            unsigned = suf[0] == 'u' if len(suf) == 2 else dec is None
            if unsigned:
                if not 0 <= v < 1 << bits or sign == '-':
                    raise _Unparsable(s)
                if v >= 1 << bits - 1:
                    v -= 1 << bits
            elif not -(1 << bits - 1) <= v < 1 << bits - 1:
                raise _Unparsable(s)
        i = m.end()
        if _RE_WORD.match(s, i):
            raise _Unparsable(s)
        return v, i
    m = _RE_WORD.match(s, i)
    if not m:
        raise _Unparsable(s)
    w, i = m.group(), m.end()
    if s.startswith('(', _snbt_ws(s, i)):       # bool(x); uuid: not modelled
        if w != 'bool':
            raise _Unparsable(s)
        v, i = _snbt_value(s, _snbt_ws(s, i) + 1)
        i = _snbt_ws(s, i)
        if type(v) not in (int, float) or not s.startswith(')', i):
            raise _Unparsable(s)
        return int(v != 0), i + 1
    low = w.lower()
    return (1 if low == 'true' else 0 if low == 'false' else w), i


def _parse_nbt_value(s: str):
    """The SNBT value [s] is, all of it; _Unparsable otherwise."""
    if _RE_PLAIN_INT.match(s):
        return int(s)
    v, i = _snbt_value(s, 0)
    if i != len(s):
        raise _Unparsable(s)
    return v


_RE_BARE_KEY = re.compile(r'[A-Za-z._][A-Za-z0-9._+-]*\Z')
_RE_CONTROL = re.compile('[\x00-\x1f]')
_CONTROL = {v: '\\' + k for k, v in _ESCAPES.items() if v < ' '}


def _snbt_quote(s: str) -> str:
    """Vanilla's StringTag.quoteAndEscape: in double quotes, or in single
    ones if a double quote comes before any single one."""
    a, b = s.find('"'), s.find("'")
    q = "'" if a >= 0 and (b < 0 or a < b) else '"'
    s = s.replace('\\', '\\\\').replace(q, '\\' + q)
    return q + _RE_CONTROL.sub(
        lambda m: _CONTROL.get(m.group()) or f'\\x{ord(m.group()):02X}',
        s) + q


def _snbt_text(v, sp: str) -> str:
    """[v] as vanilla prints it: with [sp] '' as a macro argument (keys
    sorted), with ' ' as a component or `data get` shows it (keys in the
    order of Java's hash table). Every fraction is a double, every other
    number an int (the sim has no float, byte, short, long or array)."""
    if type(v) is str:
        return _snbt_quote(v)
    if type(v) is dict:
        return '{' + (',' + sp).join(
            (k if _RE_BARE_KEY.match(k) and k.lower() not in ('true', 'false')
             else _snbt_quote(k)) + ':' + sp + _snbt_text(v[k], sp)
            for k in (_hash_order(v) if sp else sorted(v))) + '}'
    if type(v) is list:
        return '[' + (',' + sp).join(_snbt_text(x, sp) for x in v) + ']'
    if type(v) is float:
        return _java_double(v) + 'd'
    return str(v)


def _hash_order(keys) -> list:
    """[keys] as a java.util.HashMap iterates over them."""
    if len(keys) < 2:
        return list(keys)
    size = 16
    while len(keys) > size * 3 // 4:
        size *= 2

    def bucket(k):
        h = 0
        for c in k:
            h = h * 31 + ord(c) & 0xffffffff
        return (h ^ h >> 16) & size - 1
    return sorted(keys, key=bucket)


def _java_double(v: float) -> str:
    """Double.toString."""
    if v == 0 or 1e-3 <= abs(v) < 1e7:
        r = repr(v)
        return r if 'e' not in r else f'{v:f}'
    sign, digits, exp = decimal.Decimal(repr(v)).as_tuple()
    ds = ''.join(map(str, digits)).rstrip('0') or '0'
    e = len(digits) + exp - 1
    return f"{'-' if sign else ''}{ds[0]}.{ds[1:] or '0'}E{e}"


# --- text components (26.3; measured in t_c_*) -----------------------------
# A component value is compiled to fn(world) -> its text. Modelled: `text`,
# `score`, storage `nbt`, `extra`, lists; others show as `<kind:argument>`.
# Checked: the content's fields, `extra`, `color` and the on/off styles;
# other style fields (events, fonts, …) are accepted as they are.
_COLORS = frozenset((
    'black dark_blue dark_green dark_aqua dark_red dark_purple gold gray '
    'dark_gray blue green aqua red light_purple yellow white').split())
_STYLES = ('bold', 'italic', 'underlined', 'strikethrough', 'obfuscated')


def _component(v):
    if type(v) is str:
        return lambda world: v
    if type(v) is list and v:
        parts = [_component(x) for x in v]
        return lambda world: ''.join([p(world) for p in parts])
    if type(v) is not dict:
        raise _Unparsable(v)
    show = _component_content(v)
    c = v.get('color')
    if c is not None and not (type(c) is str and (
            c in _COLORS or re.fullmatch('#[0-9a-fA-F]{1,6}', c))):
        raise _Unparsable(v)
    for k in _STYLES:
        if k in v and type(v[k]) not in (int, float):
            raise _Unparsable(v)
    if 'extra' in v:
        if type(v['extra']) is not list:
            raise _Unparsable(v)
        extra = _component(v['extra'])
        return lambda world: show(world) + extra(world)
    return show


def _component_content(v: dict):
    def field(d, k):
        if type(d.get(k)) is not str:
            raise _Unparsable(v)
        return d[k]
    if 'text' in v:
        s = field(v, 'text')
        return lambda world: s
    for k in ('translate', 'keybind'):
        if k in v:
            s = f'<{k}:{field(v, k)}>'
            return lambda world: s
    if 'score' in v:
        sc = v['score']
        if type(sc) is not dict:
            raise _Unparsable(v)
        name, obj = field(sc, 'name'), field(sc, 'objective')
        if name.startswith('@'):
            return lambda world: f'<score:{name}>'
        if obj != 'vars':           # the only objective there is
            return lambda world: ''
        return lambda world: str(world.scores.get(name, ''))
    if 'selector' in v:
        s = f'<selector:{field(v, "selector")}>'
        return lambda world: s
    if 'nbt' in v:
        path = field(v, 'nbt')
        nodes = _nodes(path)
        if 'storage' not in v:
            if 'entity' not in v and 'block' not in v:
                raise _Unparsable(v)
            return lambda world: f'<nbt:{path}>'
        sid = field(v, 'storage')
        # `interpret` and `separator` are lenient: a value of the wrong
        # type counts as absent.
        flag = v.get('interpret')
        interpret = type(flag) in (int, float) and int(flag) != 0
        try:
            sep = _component(v['separator']) if 'separator' in v else None
        except _Unparsable:
            sep = None

        def show(world):
            out = []
            for t in _nbt_match(_storage_root(world, sid), nodes):
                if not interpret:
                    out.append(_snbt_text(t, ' '))
                    continue
                try:
                    out.append(_component(t)(world))
                except _Unparsable:
                    pass            # logged by vanilla, shows nothing
            return (sep(world) if sep else ', ').join(out)
        return show
    if 'sprite' in v or 'player' in v or 'object' in v:
        return lambda world: '<object>'
    raise _Unparsable(v)


def _data_count(world: World, sid: str, path: str) -> int:
    """How many values `if data storage SID PATH` finds."""
    nodes = _parse_path(path)
    if nodes is None:
        return 0
    root = _storage_root(world, sid)
    if _plain(nodes):
        return 0 if _walk(root, nodes) is _MISSING else 1
    return len(_nbt_match(root, nodes))


def _check_data_exists(world: World, sid: str, path: str) -> bool:
    return _data_count(world, sid, path) > 0


_NBT_STORE_TYPES = {
    'int': _d2i,
    'byte': lambda d: ((_d2i(d) + 128) & 0xFF) - 128,
    'short': lambda d: ((_d2i(d) + 32768) & 0xFFFF) - 32768,
    'long': lambda d: 0 if d != d else max(-2**63, min(2**63 - 1, int(d))),
    'float': float,
    'double': float,
}


def _store_storage(world: World, sid: str, path: str, typ: str, scale: float,
                   v: int) -> None:
    """`execute store result|success storage SID PATH TYPE SCALE`: writes
    (TYPE) (v * scale); a path that selects nothing writes nothing."""
    _storer(sid, path, typ, scale)(world, v)


_STORERS: dict = {}


def _storer(sid: str, path: str, typ: str, scale):
    """fn(world, v) for a `store … storage` target. Cached."""
    key = (sid, path, typ, scale)
    f = _STORERS.get(key)
    if f is None:
        cast = _NBT_STORE_TYPES.get(typ)
        nodes = _parse_path(path)
        if cast is None or nodes is None:
            f = lambda world, v: None
        elif typ == 'int' and scale == 1 and type(scale) is int:
            put = _setter(nodes)

            def f(world, v):
                root = world.storage.get(sid)
                if root is None:
                    root = world.storage[sid] = {}
                put(root, nodes, v)
        else:
            put = _setter(nodes)

            def f(world, v):
                d = v * scale
                val = (d if typ == 'int' and type(d) is int
                       and _INT_MIN <= d <= _INT_MAX else cast(float(d)))
                put(_storage_root(world, sid), nodes, val)
        _STORERS[key] = f
    return f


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
    raise _ReturnFromFunction((True, 0))


def _op_return_fail(world, depth, macros):
    raise _ReturnFromFunction((False, 0))


def _call_result(world):
    """What a finished `function` call reports to an `execute store`: the
    callee's `return` value, failure for `return fail`, and nothing at
    all (_NOT_FIRED) when it ran off its end (measured on the server)."""
    res = world.fn_result
    if res is None:
        return _NOT_FIRED
    if res[0]:
        return res[1]
    raise _CommandFailed()


def _noop(world, depth, macros):
    return None


# A path in a command: quoted keys and `{…}` filters may hold spaces.
# Commands are matched with re.A (`\d` is 0-9, only ASCII white space
# separates) and re.S (a macro can put a newline into a string), up to \Z
# (`$` would accept one more newline).
_QUOTED = r'''(?:"(?:[^"\\]|\\.)*"|'(?:[^'\\]|\\.)*')'''
_BRACES = r'\{(?:[^{}"\']|' + _QUOTED + r')*\}'
for _ in range(6):              # nesting depth
    _BRACES = r'\{(?:[^{}"\']|' + _QUOTED + '|' + _BRACES + r')*\}'
_P = r'((?:[^\s"\'{}]|' + _QUOTED + '|' + _BRACES + ')+)'


def _rx(pattern: str):
    return re.compile(pattern, re.A | re.S)


_RE_SCHED = _rx(r'schedule function mcaml:(\S+)')
_RE_SET = _rx(r'scoreboard players set (\S+) (\S+) (-?\d+)\Z')
_RE_RESET = _rx(r'scoreboard players reset (\S+) (\S+)\Z')
_RE_GET = _rx(r'scoreboard players get (\S+) (\S+)\Z')
_RE_ADD = _rx(r'scoreboard players add (\S+) (\S+) (-?\d+)\Z')
_RE_REMOVE = _rx(r'scoreboard players remove (\S+) (\S+) (-?\d+)\Z')
_RE_OPER = _rx(
    r'scoreboard players operation (\S+) (\S+) ([+\-*/%<>=]+) (\S+) (\S+)\Z')
_RE_FUNC_WITH = _rx(r'function mcaml:(\S+) with storage (\S+)(?: ' + _P + r')?\Z')
_RE_FUNC = _rx(r'function mcaml:(\S+)\Z')
_RE_DSET = _rx(r'data modify storage (\S+) ' + _P + r' set value (.*)\Z')
_RE_DAPPEND = _rx(r'data modify storage (\S+) ' + _P + r' append value (.*)\Z')
_RE_DREMOVE = _rx(r'data remove storage (\S+) (.+)\Z')
_RE_DGET = _rx(r'data get storage (\S+) ' + _P + r'(?: (-?[\d.]+))?\Z')
_RE_DFROM = _rx(
    r'data modify storage (\S+) ' + _P + r' (set|append) from storage (\S+)'
    r'(?: ' + _P + r')?\Z')
_RE_DSTRING = _rx(
    r'data modify storage (\S+) ' + _P + r' (set|append) string storage (\S+)'
    r'(?: ' + _P + r'(?: (-?\d+)(?: (-?\d+))?)?)?\Z')
# `data … storage` commands that parse but are not modelled (no-ops).
_RE_DSTORAGE = _rx(r'data (?:get|merge|modify|remove) storage ')
_RE_DOTHER = _rx(
    r'data (?:merge storage \S+ .+|get storage \S+|modify storage \S+ '
    + _P + r' (?:(?:prepend|insert -?\d+|merge) .+'
    r'|(?:set|append) (?:from|string) (?:entity|block) .+))\Z')
_RE_RETURN_N = _rx(r'return (-?\d+)\Z')
_RE_TAG = _rx(r'tag (.+) (add|remove) (\S+)\Z')


def _nbt_factory(text: str):
    """Fresh value per execution for mutable NBT (lists/compounds are
    mutated in place later, e.g. `append`); constants are shared."""
    v = _parse_nbt_value(text)
    if type(v) is dict and not v:
        return dict
    if type(v) is list and not v:
        return list
    if isinstance(v, (list, dict)):
        return lambda: _nbt_copy(v)
    return lambda: v


_RE_AMOUNT = _rx(r'scoreboard players (set|add|remove) ')


def _bad_amount(cmd: str) -> bool:
    """`scoreboard players set|add|remove HOLDER OBJECTIVE N` whose N
    vanilla does not accept: `add`/`remove` take 0..2^31-1, `set` int32."""
    m = _RE_AMOUNT.match(cmd)
    if not m:
        return False
    holder = _token(cmd, m.end())       # a selector may hold spaces
    toks = cmd[holder[1]:].split(' ') if holder else ()
    if len(toks) != 3 or not _RE_INT.match(toks[2]):
        return True
    return not ((_INT_MIN if m.group(1) == 'set' else 0)
                <= int(toks[2]) <= _INT_MAX)


_RE_INT = _rx(r'-?\d+\Z')


def _compile_plain(cmd: str):
    if cmd == 'return 0':
        return _op_return0
    if cmd == 'return fail':
        return _op_return_fail
    m = _RE_RETURN_N.match(cmd)
    if m:
        res = (True, int(m.group(1)))

        def op(world, depth, macros):
            raise _ReturnFromFunction(res)
        return op

    # return run <command> — execute the command, then return from the
    # current function (MC 1.20.5+). MCaml emits this for every TTail
    # dispatch so the caller frame cannot fall through into the guarded
    # lines that follow the tail call in the file.
    if cmd.startswith('return run '):
        inner = _compile_line(cmd[len('return run '):])

        def op(world, depth, macros):
            # ReturnFromCommandCustomModifier discards the frame BEFORE the
            # inner command runs: the function returns even if it fails.
            # Its result is the inner command's (measured on the server):
            # a value, failure (the command threw, a gate let nothing
            # through, or the called function ran off its end), or —
            # for a call that could not start — no result at all.
            try:
                r = inner(world, depth, macros)
            except _CallFailed:
                raise _ReturnFromFunction(None)
            except _CommandFailed:
                raise _ReturnFromFunction((False, 0))
            if r is _NOT_FIRED:
                raise _ReturnFromFunction((False, 0))
            raise _ReturnFromFunction((True, 0 if r is None else r))
        return op

    if cmd == 'time query gametime':
        def op(world, depth, macros):
            return world.gametime
        return op

    if cmd.startswith('say '):
        said = text(cmd[4:])

        def op(world, depth, macros):
            world.say.append(said)
            return 1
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

    m = _RE_RESET.match(cmd)
    if m:
        name = m.group(1)

        def op(world, depth, macros):
            world.scores.pop(name, None)
            return 1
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
        if path is not None:
            _nodes(path)

        def op(world, depth, macros):
            # FunctionCommand: the path must select exactly one compound
            # holding every `$(key)` the callee uses; otherwise the call
            # fails before the callee starts (and costs nothing).
            macro_data = (_single(world, sid, path) if path is not None
                          else _storage_root(world, sid))
            if type(macro_data) is not dict:
                raise _CallFailed()
            # The arguments are substituted when the call starts: a write to
            # the record inside the callee must not reach its later lines.
            macro_data = {k: copy.deepcopy(v) if type(v) in (dict, list) else v
                          for k, v in macro_data.items()}
            run_function(world, fname, depth + 1, macros=macro_data)
            return _call_result(world)
        return op

    m = _RE_FUNC.match(cmd)
    if m:
        fname = m.group(1)

        def op(world, depth, macros):
            run_function(world, fname, depth + 1)
            return _call_result(world)
        return op

    m = _RE_DSET.match(cmd)
    if m:
        sid, path, new = m.group(1), m.group(2), _nbt_factory(m.group(3))
        nodes = _nodes(path)
        put = _setter(nodes)

        def op(world, depth, macros):
            # The number of values changed; none ("Nothing changed", an
            # index past the end) fails.
            n = put(_storage_root(world, sid), nodes, new())
            if not n:
                raise _CommandFailed()
            return n
        return op

    m = _RE_DAPPEND.match(cmd)
    if m:
        sid, path, new = m.group(1), m.group(2), _nbt_factory(m.group(3))
        nodes = _nodes(path)

        def op(world, depth, macros):
            n = _nbt_append(_storage_root(world, sid), nodes,
                            lambda: (new(),))
            if not n:
                raise _CommandFailed()      # not a list
            return n
        return op

    m = _RE_DFROM.match(cmd)
    if m:
        sid, path, how, ssid, spath = m.groups()
        nodes = _nodes(path)
        snodes = _nodes(spath) if spath is not None else ()

        def op(world, depth, macros):
            vs = _nbt_match(_storage_root(world, ssid), snodes)
            if not vs:
                raise _CommandFailed()      # no source value
            return _modify(world, sid, nodes, how, vs)
        return op

    m = _RE_DSTRING.match(cmd)
    if m:
        sid, path, how, ssid, spath, start, end = m.groups()
        nodes = _nodes(path)
        snodes = _nodes(spath) if spath is not None else ()
        start = None if start is None else int(start)
        end = None if end is None else int(end)

        def op(world, depth, macros):
            vs = _nbt_match(_storage_root(world, ssid), snodes)
            if not vs:
                raise _CommandFailed()
            return _modify(world, sid, nodes, how,
                           [_substring(v, start, end) for v in vs])
        return op

    m = _RE_DREMOVE.match(cmd)
    if m:
        sid, path = m.group(1), m.group(2)
        nodes = _nodes(path)

        def op(world, depth, macros):
            n = _nbt_remove(_storage_root(world, sid), nodes)
            if not n:
                raise _CommandFailed()      # nothing removed
            return n
        return op

    m = _RE_DGET.match(cmd)
    if m:
        sid, path = m.group(1), m.group(2)
        scale = m.group(3)
        scale = None if scale is None else _num(scale)
        _nodes(path)
        get = _getter(path)

        def op(world, depth, macros):
            v = get(_storage_root(world, sid))
            t = type(v)
            if t is int:
                if scale == 1:
                    return v if _INT_MIN <= v <= _INT_MAX else \
                        _floor_sat(float(v))
                return _floor_sat(v * scale if scale is not None else v)
            if t is float:
                return _floor_sat(v * scale if scale is not None else v)
            if v is _MISSING or scale is not None:
                raise _CommandFailed()
            return len(v)
        return op

    if _RE_DSTORAGE.match(cmd) and not _RE_DOTHER.match(cmd):
        raise _Unparsable(cmd)

    ent = _compile_entity_command(cmd)
    if ent is not None:
        return ent

    for _p in _VIZ_COMMANDS:
        if cmd.startswith(_p):
            def op(world, depth, macros):
                world.viz.append(text(cmd))
            return op

    return _noop


def _modify(world, sid, nodes, how, values) -> int:
    """`data modify … set|append` with the source's [values]: `set` takes
    the last one, `append` adds all."""
    root = _storage_root(world, sid)
    if how == 'set':
        n = _nbt_set(root, nodes, _nbt_copy(values[-1]))
    else:
        values = [_nbt_copy(v) for v in values]     # `x append from x[]`
        n = _nbt_append(root, nodes, lambda: [_nbt_copy(v) for v in values])
    if not n:
        raise _CommandFailed()
    return n


def _substring(v, start, end) -> str:
    """`set string` of a source value: a number is written out (a double
    with its `d`), a list or compound fails; negative positions count from
    the end, and a range outside the string fails."""
    if type(v) in (list, dict):
        raise _CommandFailed()
    s = v if type(v) is str else _snbt_text(v, '')
    if start is None:
        return s
    n = len(s)
    lo = start if start >= 0 else n + start
    hi = n if end is None else end if end >= 0 else n + end
    if not 0 <= lo <= hi <= n:
        raise _CommandFailed()
    return s[lo:hi]


def _num(text: str):
    try:
        return int(text)
    except ValueError:
        return float(text)


# macro line -> [text, key, text, key, …, text]
_TEMPLATES: dict = {}


def _template(line: str) -> list:
    parts = _TEMPLATES.get(line)
    if parts is None:
        parts = _TEMPLATES[line] = _MACRO_KEY_RE.split(
            line[1:] if line.startswith('$') else line)
    return parts


def _macro_text(v) -> str:
    """What `$(key)` becomes: a string's contents as they are, a number in
    plain decimal notation, a list or compound as SNBT."""
    if type(v) is str:
        return v
    if type(v) is float:
        d = decimal.Decimal(repr(v)).quantize(
            decimal.Decimal('1e-15'), context=_DECIMAL)
        s = f'{d:f}'.rstrip('0').rstrip('.')
        return re.sub(r'^(-?)0\.', r'\1.', s)      # Java: `.5`
    return str(v) if type(v) is int else _snbt_text(v, '')


_DECIMAL = decimal.Context(prec=400, rounding=decimal.ROUND_HALF_EVEN)


def _apply_macros(line: str, macros: dict | None) -> str:
    """[line] without its `$`, each `$(key)` replaced once: a `$(…)` in an
    argument stays text."""
    parts = _template(line)
    if not macros:
        return line[1:] if line.startswith('$') else line
    out = list(parts)
    for i in range(1, len(parts), 2):
        k = parts[i]
        out[i] = _macro_text(macros[k]) if k in macros else f'$({k})'
    return ''.join(out)


# --- conditions ---

_RE_C_RANGE = _rx(r'score (\S+) (\S+) matches (-?\d+)\.\.(-?\d+)\Z')
_RE_C_GE = _rx(r'score (\S+) (\S+) matches (-?\d+)\.\.\Z')
_RE_C_LE = _rx(r'score (\S+) (\S+) matches \.\.(-?\d+)\Z')
_RE_C_EQ = _rx(r'score (\S+) (\S+) matches (-?\d+)\Z')
_RE_C_CMP = _rx(r'score (\S+) (\S+) ([<>=!]+) (\S+) (\S+)\Z')
_RE_C_DATA = _rx(r'data storage (\S+) (.+)\Z')
_CMP = {'=': lambda a, b: a == b, '<': lambda a, b: a < b,
        '>': lambda a, b: a > b, '<=': lambda a, b: a <= b,
        '>=': lambda a, b: a >= b}
_CONDS: dict = {}
# pred -> (score name, N) for `score X o matches N` predicates.
_MATCHES_EQ: dict = {}
# pred -> fn(world) -> int: the result of a passing terminal `if` that
# counts (`if data`: the number of matching values) instead of giving 1.
_COND_COUNT: dict = {}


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
            _nodes(path)
            c = lambda world: _check_data_exists(world, sid, path)
            # `store result … if data …` stores the number of matches.
            _COND_COUNT[c] = lambda world: _data_count(world, sid, path)
    _CONDS[cond] = c
    return c


def _eval_score_condition(world: World, cond: str) -> bool:
    return _compile_cond(cond)(world)


def _eval_condition(world: World, cond_str: str) -> bool:
    return _compile_cond(cond_str)(world)


# --- entities: selectors and the entity commands ---------------------------
# Model (measured on the 26.3 server, 2026-12-08; cases in
# verify/tests/sim_semantics/): a selector picks entities from
# World.entities in list (= spawn) order. Supported: `@e @s @p @a @r @n`
# and a bare player name, with arguments type= (incl. `!`, with or without
# `minecraft:`), tag= (repeatable, `!`, empty = no tags), name=, limit=,
# sort=nearest|furthest|arbitrary|random, distance=, x= y= z=.
# Approximations: `@r` and sort=random take list order (the sim stays
# deterministic); `^` local coordinates are treated as `~`. Anything else
# (other arguments, `#` type tags, selectors as score holders) is not
# modelled: a command using it keeps the sim's old behaviour (a no-op;
# for kill/tellraw/summon a logged viz line).
_SEL_DEFAULTS = {          # base -> (players only, default sort, limit)
    'e': (False, 'arbitrary', None), 'a': (True, 'arbitrary', None),
    'p': (True, 'nearest', 1), 'r': (True, 'random', 1),
    'n': (False, 'nearest', 1), 's': (False, 'arbitrary', None),
}
_SELECTORS: dict = {}


def _parse_range(text: str):
    """`a..b` / `a..` / `..b` / `a` -> (lo, hi) of floats (None = open)."""
    try:
        if '..' in text:
            lo, hi = text.split('..', 1)
            return (float(lo) if lo else None, float(hi) if hi else None)
        v = float(text)
        return (v, v)
    except ValueError:
        return None


def _compile_selector(text: str):
    """Selector text -> fn(world) -> [Entity] (in vanilla's order), or
    None when it uses something the sim does not model."""
    if text in _SELECTORS:
        return _SELECTORS[text]
    fn = None
    if text.startswith('@'):
        fn = _compile_selector_at(text)
    elif re.fullmatch(r'[A-Za-z0-9_]{1,16}', text):
        name = text

        def fn(world):
            return [e for e in world.entities
                    if e.type == 'minecraft:player' and e.name == name]
    _SELECTORS[text] = fn
    return fn


def _split_commas(s: str) -> list[str]:
    """Split on top-level commas (outside brackets, braces and quotes)."""
    parts = []
    depth = 0
    quote = None
    current = []
    for ch in s:
        if quote:
            current.append(ch)
            if ch == quote:
                quote = None
        elif ch in '"\'':
            quote = ch
            current.append(ch)
        elif ch in ('{', '['):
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
    return [p.strip() for p in parts if p.strip()]


def _compile_selector_at(text: str):
    m = re.fullmatch(r'@([eaprns])(?:\[(.*)\])?', text, re.S)
    if not m:
        return None
    base = m.group(1)
    players, sort, limit = _SEL_DEFAULTS[base]
    tests = []                       # predicates on an Entity
    dist = None
    origin = [None, None, None]
    for arg in _split_commas(m.group(2) or ''):
        if '=' not in arg:
            return None
        k, v = (x.strip() for x in arg.split('=', 1))
        neg = v.startswith('!')
        val = v[1:] if neg else v
        if k == 'type':
            if val.startswith('#') or not val:
                return None
            t = val if ':' in val else 'minecraft:' + val
            tests.append((lambda t, neg: lambda e: (e.type == t) != neg)(t, neg))
        elif k == 'tag':
            if val == '':
                tests.append((lambda neg: lambda e: bool(e.tags) == neg)(neg))
            else:
                tests.append((lambda t, neg: lambda e: (t in e.tags) != neg)(val, neg))
        elif k == 'name':
            nm = val.strip('"\'')
            tests.append((lambda n, neg: lambda e: (e.name == n) != neg)(nm, neg))
        elif k == 'limit' and not neg:
            try:
                limit = int(val)
            except ValueError:
                return None
            if limit < 1:
                return None
        elif k == 'sort' and not neg and val in ('nearest', 'furthest',
                                                  'arbitrary', 'random'):
            sort = val
        elif k == 'distance' and not neg:
            dist = _parse_range(val)
            if dist is None:
                return None
        elif k in ('x', 'y', 'z') and not neg:
            try:
                origin['xyz'.index(k)] = float(val)
            except ValueError:
                return None
        else:
            return None
    if base == 's':
        limit = None
    lo2 = None if dist is None or dist[0] is None else dist[0] ** 2
    hi2 = None if dist is None or dist[1] is None else dist[1] ** 2
    ox, oy, oz = origin

    def select(world):
        px, py, pz = world.position
        o = (px if ox is None else ox, py if oy is None else oy,
             pz if oz is None else oz)
        if base == 's':
            cands = [world.executor] if world.executor is not None else []
        else:
            cands = world.entities
        out = []
        for e in cands:
            if players and e.type != 'minecraft:player':
                continue
            if not all(t(e) for t in tests):
                continue
            if dist is not None:
                d2 = sum((a - b) ** 2 for a, b in zip(e.pos, o))
                if (lo2 is not None and d2 < lo2) or \
                        (hi2 is not None and d2 > hi2):
                    continue
            out.append(e)
        if sort in ('nearest', 'furthest') and len(out) > 1:
            out.sort(key=lambda e: sum((a - b) ** 2 for a, b in zip(e.pos, o)),
                     reverse=(sort == 'furthest'))
        return out if limit is None else out[:limit]
    return select


def _compile_coords(toks: list[str]):
    """Three coordinate tokens -> fn(pos) -> pos, or None. As vanilla's
    Vec3Argument (summon, positioned): an absolute INTEGER x or z means
    the block's centre (+0.5)."""
    if len(toks) != 3:
        return None
    parts = []
    for axis, t in enumerate(toks):
        if t[:1] in ('~', '^'):
            try:
                off = float(t[1:]) if len(t) > 1 else 0.0
            except ValueError:
                return None
            parts.append((True, off))
        else:
            try:
                v = float(t)
            except ValueError:
                return None
            if axis != 1 and re.fullmatch(r'-?\d+', t):
                v += 0.5
            parts.append((False, v))
    return lambda pos: tuple(p + v if rel else v
                             for (rel, v), p in zip(parts, pos))


def _summon_tags(nbt: str) -> list[str]:
    m = re.search(r'\bTags\s*:\s*\[([^\]]*)\]', nbt)
    if not m:
        return []
    return [t.strip().strip('"\'') for t in m.group(1).split(',') if t.strip()]


def _compile_entity_command(cmd: str):
    """summon / kill / tellraw / tag over the entity model, or None."""
    if cmd.startswith('summon '):
        toks = cmd.split(' ', 5)
        etype = toks[1]
        coords = _compile_coords(toks[2:5]) if len(toks) >= 5 else (
            (lambda pos: pos) if len(toks) == 2 else None)
        if coords is None:
            return None
        tags = _summon_tags(toks[5]) if len(toks) > 5 else []

        def op(world, depth, macros):
            world.viz.append(text(cmd))
            world.summon(etype, coords(world.position), tags)
            return 1
        return op
    if cmd.startswith('kill '):
        sel = _compile_selector(cmd[5:].strip())
        if sel is None:
            return None

        def op(world, depth, macros):
            world.viz.append(text(cmd))
            hit = sel(world)
            if not hit:
                raise _CommandFailed()      # "No entity was found"
            ids = {id(e) for e in hit}
            world.entities[:] = [e for e in world.entities if id(e) not in ids]
            return len(hit)
        return op
    if cmd.startswith('tellraw '):
        target = _token(cmd, 8)
        if target is None:
            return None
        if cmd[target[1]:target[1] + 1] != ' ':
            raise _Unparsable(cmd)
        show = _component(_parse_nbt_value(cmd[target[1] + 1:]))
        sel = _compile_selector(target[0])
        if sel is None:
            def op(world, depth, macros):
                world.viz.append(text(cmd))
                world.chat.append(text(show(world)))
            return op

        def op(world, depth, macros):
            world.viz.append(text(cmd))
            world.chat.append(text(show(world)))
            n = sum(1 for e in sel(world) if e.type == 'minecraft:player')
            if not n:
                raise _CommandFailed()      # "No player was found"
            return n
        return op
    m = _RE_TAG.match(cmd)
    if m:
        sel = _compile_selector(m.group(1))
        if sel is None:
            return None
        add, name = m.group(2) == 'add', m.group(3)

        def op(world, depth, macros):
            n = 0
            for e in sel(world):
                if (name in e.tags) != add:
                    (e.tags.append if add else e.tags.remove)(name)
                    n += 1
            if not n:
                raise _CommandFailed()
            return n
        return op
    return None


def _token(s: str, i: int):
    """(token, index after it) of the space-separated token at s[i:],
    keeping [...], {...} and quoted text together; None at the end."""
    n = len(s)
    while i < n and s[i] == ' ':
        i += 1
    if i >= n:
        return None
    j = i
    depth = 0
    quote = None
    while j < n:
        c = s[j]
        if quote:
            if c == '\\':
                j += 1
            elif c == quote:
                quote = None
        elif c in '"\'':
            quote = c
        elif c in '[{':
            depth += 1
        elif c in ']}':
            depth -= 1
        elif c == ' ' and depth <= 0:
            break
        j += 1
    return s[i:j], j


# --- execute chains ---

_RE_X_STORE_RS = _rx(r'store result score (\S+) (\S+) (.+)\Z')
_RE_X_STORE_SS = _rx(r'store success score (\S+) (\S+) (.+)\Z')
_RE_X_STORE_RST = _rx(
    r'store (result|success) storage (\S+) ' + _P + r' '
    r'(byte|short|int|long|float|double) (-?[\d.]+) (.+)\Z')
_RE_X_IF_M = _rx(r'if (score \S+ \S+ matches \S+)( .+)?\Z')
_RE_X_UNLESS_M = _rx(r'unless (score \S+ \S+ matches \S+)( .+)?\Z')
_RE_X_IF_CMP = _rx(r'if (score \S+ \S+ [<>=!]+ \S+ \S+)( .+)?\Z')
_RE_X_UNLESS_CMP = _rx(r'unless (score \S+ \S+ [<>=!]+ \S+ \S+)( .+)?\Z')
_RE_X_IF_DATA = _rx(r'if (data storage \S+ ' + _P[1:-1] + r')( .+)?\Z')
_RE_X_UNLESS_DATA = _rx(r'unless (data storage \S+ ' + _P[1:-1] + r')( .+)?\Z')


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
            store_mode = m.group(1)
            store_target = ('storage', m.group(2), m.group(3), m.group(4),
                            _num(m.group(5)))
            _nodes(m.group(3))
            rest = m.group(6)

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
        elif rest.startswith(('if data storage ', 'unless data storage ')):
            raise _Unparsable(rest)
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
        store = _storer(*store_target[1:])
    success_mode = store_mode == 'success'
    last_count = (_COND_COUNT.get(last[1]) if terminal and last[0]
                  else None)

    def op(world, depth, macros):
        for want, pred in gates:
            if pred(world) is not want:
                return _NOT_FIRED
        if terminal:
            if last[1](world) is not last[0]:
                store(world, 0)
                raise _CommandFailed()
            r = last_count(world) if last_count is not None else 1
        else:
            try:
                r = inner(world, depth, macros)
            except _CommandFailed:
                store(world, 0)
                raise
            except _ReturnFromFunction as ret:
                # `… run return <n>` / `run return run …`: the store sees
                # the returned value before the function returns.
                if ret.result is not None:
                    ok, v = ret.result
                    store(world, (1 if success_mode else v) if ok else 0)
                raise
            if r is _NOT_FIRED:
                return _NOT_FIRED
            if r is None:
                r = 0
        store(world, 1 if success_mode else r)
        return r
    return op


# --- execute chains with forks (as/at/positioned/…, if entity) -------------
# Vanilla (1.20.3+ BuildContexts, measured on the 26.3 server 2026-12-08,
# verify/tests/sim_semantics/e_*): every subcommand maps the current list
# of sources (executor, position) to a new list — `as`/`at`/`positioned
# as`/`rotated as`/`facing entity` fork once per selected entity (none:
# the chain stops, no store fires), `if/unless` filter, `summon` creates
# one entity per source, `on <relation>` finds nothing (no relations are
# modelled). The terminal command then runs once per surviving source,
# with `@s`/`~` bound to it; every `store` of the chain fires for each
# run (the last one wins); a failing run stores 0 and the next source
# still runs. `return run` (anywhere in the chain) returns from the
# function after the FIRST run. Command quota: each subcommand costs 1
# once (not per source), each terminal run costs 1 (`function` and
# `return <n>` as elsewhere). Chains without such subcommands keep the
# single-source fast path (_compile_execute).
_GENERAL: dict = {}
# Cheap pre-filter: a line without one of these words cannot fork.
_GENERAL_HINT = re.compile(
    r' (?:as|at|positioned|rotated|facing|in|align|anchored|on|summon|'
    r'entity) |(?<!execute) store (?:result|success) '
    r'| (?:if|unless) function ')


def _if_function(world: World, fname: str) -> int:
    """`execute if function`: run it (one call deeper than the chain);
    1 iff it returned a nonzero value (measured on 26.3: running off the
    end, `return fail` and `return 0` all fail the condition)."""
    run_function(world, fname, world.cur_depth + 1)
    res = world.fn_result
    return 1 if res is not None and res[0] and res[1] != 0 else 0
_CTX_WORDS = frozenset(('as', 'at', 'positioned', 'rotated', 'facing', 'in',
                        'align', 'anchored', 'on', 'summon'))


def _general(text: str):
    """(op, stages) for a line whose execute chain forks or uses `if
    entity`, else None. Cached by text."""
    g = _GENERAL.get(text, _MISSING)
    if g is _MISSING:
        g = (_parse_general(text) if _GENERAL_HINT.search(text) else None)
        _GENERAL[text] = g
    return g


def _fork_stage(sel, how):
    def st(world, src):
        ents = sel(world)
        if how == 'as':
            return [(e, src[1]) for e in ents]
        if how == 'at':
            return [(src[0], e.pos) for e in ents]
        return [src for _ in ents]          # rotated as / facing entity
    return st


def _parse_general(text: str):
    retrun = False
    # `return run` before the first subcommand is reached unconditionally:
    # the function returns even when no source reaches the terminal.
    retrun_outer = text.startswith('return run ')
    general = False
    stores = []
    stages = []          # fn(world, src) -> [src]
    conds = []           # parallel to stages: cond tuple or None
    nsub = 0
    i = 0
    term = None
    while True:
        if text.startswith('return run ', i):
            retrun = True
            i += 11
            continue
        if not text.startswith('execute ', i):
            term = text[i:]
            break
        i += 8
        ran = False
        seg = 0             # subcommands so far in this `execute`
        while True:
            t = _token(text, i)
            if t is None:
                break
            w, i = t
            if w == 'run':
                i += 1
                ran = True
                break
            nsub += 1
            seg += 1
            if w == 'store' and seg > 1:
                # A store after another subcommand (or a second store):
                # the single-source fast path only parses a leading one.
                general = True
            if w in _CTX_WORDS:
                general = True
            if w in ('as', 'at'):
                t = _token(text, i)
                sel = t and _compile_selector(t[0])
                if sel is None:
                    return None
                i = t[1]
                stages.append(_fork_stage(sel, w))
                conds.append(None)
            elif w in ('positioned', 'rotated', 'facing'):
                t = _token(text, i)
                if t is None:
                    return None
                sub = t[0]
                if (w, sub) in (('positioned', 'as'), ('rotated', 'as'),
                                ('facing', 'entity')):
                    t = _token(text, t[1])
                    sel = t and _compile_selector(t[0])
                    if sel is None:
                        return None
                    i = t[1]
                    if w == 'facing':
                        t = _token(text, i)      # eyes | feet
                        if t is None:
                            return None
                        i = t[1]
                    stages.append(_fork_stage(
                        sel, 'at' if w == 'positioned' else 'rot'))
                    conds.append(None)
                    continue
                n = 2 if w == 'rotated' else 3
                toks = []
                for _ in range(n):
                    t = _token(text, i)
                    if t is None:
                        return None
                    toks.append(t[0])
                    i = t[1]
                if w == 'positioned':
                    f = _compile_coords(toks)
                    if f is None:
                        return None
                    stages.append(lambda world, src, f=f:
                                  [(src[0], f(src[1]))])
                    conds.append(None)
            elif w in ('in', 'anchored'):
                t = _token(text, i)
                if t is None:
                    return None
                i = t[1]
            elif w == 'align':
                t = _token(text, i)
                if t is None:
                    return None
                axes = t[0]
                i = t[1]
                stages.append(lambda world, src, axes=axes: [(src[0], tuple(
                    float(math.floor(c)) if a in axes else c
                    for a, c in zip('xyz', src[1])))])
                conds.append(None)
            elif w == 'on':
                t = _token(text, i)
                if t is None:
                    return None
                i = t[1]
                stages.append(lambda world, src: [])
                conds.append(None)
            elif w == 'summon':
                t = _token(text, i)
                if t is None:
                    return None
                etype = t[0]
                i = t[1]
                stages.append(lambda world, src, et=etype:
                              [(world.summon(et, src[1]), src[1])])
                conds.append(None)
            elif w in ('if', 'unless'):
                want = w == 'if'
                t = _token(text, i)
                if t is None:
                    return None
                kind, i = t
                if kind == 'function':
                    # Runs the function; passes iff it returned a nonzero
                    # value (no return / `return fail` / 0 fail).
                    general = True
                    t = _token(text, i)
                    if t is None or not t[0].startswith('mcaml:'):
                        return None
                    i = t[1]
                    count = (lambda fname: lambda world:
                             _if_function(world, fname))(t[0][6:])
                elif kind == 'entity':
                    general = True
                    t = _token(text, i)
                    sel = t and _compile_selector(t[0])
                    if sel is None:
                        return None
                    i = t[1]
                    count = (lambda sel: lambda world: len(sel(world)))(sel)
                elif kind == 'score':
                    toks = []
                    for _ in range(3):
                        t = _token(text, i)
                        if t is None:
                            return None
                        toks.append(t[0])
                        i = t[1]
                    for _ in range(1 if toks[2] == 'matches' else 2):
                        t = _token(text, i)
                        if t is None:
                            return None
                        toks.append(t[0])
                        i = t[1]
                    if toks[0].startswith('@') or \
                            (len(toks) == 5 and toks[3].startswith('@')):
                        return None
                    pred = _compile_cond('score ' + ' '.join(toks))
                    if pred is _never:
                        return None
                    count = (lambda p: lambda world: 1 if p(world) else 0)(pred)
                elif kind == 'data':
                    toks = []
                    for _ in range(3):
                        t = _token(text, i)
                        if t is None:
                            return None
                        toks.append(t[0])
                        i = t[1]
                    if toks[0] != 'storage':
                        return None
                    count = (lambda sid, p: lambda world:
                             _data_count(world, sid, p))(toks[1], toks[2])
                else:
                    return None
                cond = (want, count)
                stages.append((lambda want, count: lambda world, src:
                               [src] if (count(world) > 0) is want else [])
                              (want, count))
                conds.append(cond)
            elif w == 'store':
                t = _token(text, i)
                if t is None or t[0] not in ('result', 'success'):
                    return None
                success = t[0] == 'success'
                t = _token(text, t[1])
                if t is None:
                    return None
                if t[0] == 'score':
                    t1 = _token(text, t[1])
                    t2 = t1 and _token(text, t1[1])
                    if t2 is None or t1[0].startswith('@'):
                        return None
                    i = t2[1]
                    holder = t1[0]
                    stores.append((success, (lambda h: lambda world, v:
                                             world.scores.__setitem__(h, v))(holder)))
                elif t[0] == 'storage':
                    toks = []
                    j = t[1]
                    for _ in range(4):
                        t = _token(text, j)
                        if t is None:
                            return None
                        toks.append(t[0])
                        j = t[1]
                    i = j
                    sid, path, typ, scale = toks
                    if typ not in _NBT_STORE_TYPES:
                        return None
                    try:
                        sc = _num(scale)
                    except ValueError:
                        return None
                    stores.append((success, (lambda sid, path, typ, sc:
                                             lambda world, v: _store_storage(
                                                 world, sid, path, typ, sc, v))(
                                                     sid, path, typ, sc)))
                else:
                    return None
            else:
                return None
        if not ran:
            term = None
            break
    if not general:
        return None
    # Terminal: a command, or (no `run`) the chain's last condition.
    term_cond = None
    if term is None:
        if not conds or conds[-1] is None:
            return None
        term_cond = conds[-1]
        stages.pop()
        conds.pop()
        nsub -= 1
        term_op = None
        free = False
        is_call = False
    else:
        if not term or term.startswith('execute '):
            return None
        term_op = _compile_dispatch(term)
        is_call = term.startswith('function ')
        free = bool(_RE_RET_VAL.match(term))
    line = text
    stages_t = tuple(stages)

    def run_one(world, depth, macros):
        if not is_call:
            limit = world.chain_limit
            if limit is not None and world.chain_count >= limit:
                _overrun(world, line)
            if not free:
                world.chain_count += 1
        if term_cond is not None:
            n = term_cond[1](world)
            if (n > 0) is not term_cond[0]:
                raise _CommandFailed()
            return n if term_cond[0] else 1
        return term_op(world, depth, macros)

    def op(world, depth, macros):
        saved = (world.executor, world.position)
        world.cur_depth = depth
        try:
            srcs = [saved]
            for st in stages_t:
                nxt = []
                for src in srcs:
                    world.executor, world.position = src
                    nxt.extend(st(world, src))
                srcs = nxt
                if not srcs:
                    break
            result = _NOT_FIRED
            failed = False
            for src in srcs:
                world.executor, world.position = src
                try:
                    r = run_one(world, depth, macros)
                except _ReturnFromFunction as ret:
                    if ret.result is not None:
                        ok, v = ret.result
                        for s_ok, store in stores:
                            store(world, (1 if s_ok else v) if ok else 0)
                    raise
                except _CallFailed:
                    if retrun:
                        raise _ReturnFromFunction(None)
                    for _s, store in stores:
                        store(world, 0)
                    failed, result = True, _NOT_FIRED
                    continue
                except _CommandFailed:
                    if retrun:
                        raise _ReturnFromFunction((False, 0))
                    for _s, store in stores:
                        store(world, 0)
                    failed, result = True, _NOT_FIRED
                    continue
                failed = False
                if r is _NOT_FIRED:
                    if retrun:
                        raise _ReturnFromFunction((False, 0))
                    result = r
                    continue
                if r is None:
                    r = 0
                for s_ok, store in stores:
                    store(world, 1 if s_ok else r)
                result = r
                if retrun:
                    raise _ReturnFromFunction((True, r))
            if retrun_outer:
                # Nothing reached the terminal: like a failed gate.
                raise _ReturnFromFunction((False, 0))
            if failed:
                raise _CommandFailed()
            return result
        finally:
            world.executor, world.position = saved
    return op, nsub


# --- command quota (maxCommandChainLength) shape of a line ---

# Terminal kinds: costs 1 / a function call (the callee charges 1) /
# `return <n>` (free) / `return run <cmd>` (costs 1; ends the function).
_T_CMD, _T_CALL, _T_RET, _T_RETRUN = 0, 1, 2, 3
_RE_RET_VAL = re.compile(r'return (?:-?\d+|fail)$')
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
    if text.startswith(('execute ', 'return run ')):
        g = _general(text)
        if g is not None:
            shape = (g[1], _T_CALL, ())
            _SHAPES[text] = shape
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
    if _IF_FUNCTION.search(line):
        # Whether the terminal is reached depends on running the tested
        # function, which a prediction must not do; that function's own
        # lines are checked as they come.
        return False
    if not _gates_pass(world, gates):
        return False
    return n + (kind != _T_RET) > limit


_IF_FUNCTION = re.compile(r'\b(?:if|unless) function ')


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
        # The callee charges its call (a forking chain, shaped as a call,
        # charges each terminal run itself).
        return op(world, depth, macros)
    if limit is not None and world.chain_count >= limit \
            and _gates_pass(world, gates):
        _overrun(world, line)
    if kind == _T_RET:
        return op(world, depth, macros)
    # `return run execute if A run …` returns even when A fails, but its
    # terminal was not reached and costs nothing (measured).
    reached = kind != _T_RETRUN or _gates_pass(world, gates)
    try:
        r = op(world, depth, macros)
    except _CommandFailed:
        world.chain_count += 1
        raise
    except _ReturnFromFunction:
        world.chain_count += reached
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
        if text in _BAD or (text.startswith('scoreboard players ')
                            and _bad_amount(text)):
            raise _Unparsable(text)
        g = (_general(text) if text.startswith(('execute ', 'return run '))
             else None)
        op = (g[0] if g is not None
              else _compile_execute(text[8:]) if text.startswith('execute ')
              else _compile_plain(text))
        _OPS[text] = op
    return op


def _op_unparsable(world, depth, macros):
    raise _CommandFailed()


# Texts found to be unparsable by _unparsable.
_BAD: set = set()


def _compile_line(line: str):
    """Op equivalent to executing [line] as a function line: a leading `$`
    marks a macro line, substituted from the call's macros at run time
    (or just dropped when the call has none)."""
    if not line.startswith('$'):
        return _compile_dispatch(line)
    try:
        static = _compile_dispatch(line[1:])
    except _Unparsable:         # until its `$(…)` are filled in
        static = _op_unparsable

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
    except (_CommandFailed, _Unparsable):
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
_JAVA_TRIM = ''.join(map(chr, range(33)))      # String.trim
_MACRO_KEY_RE = re.compile(r'\$\(([A-Za-z0-9_]+)\)')


class _Entries(list):
    """A function's compiled lines, plus what calling it needs: whether
    it has macro (`$`) lines (then it must be called `with` arguments)
    and the `$(key)` names they use (each must be in the arguments)."""
    __slots__ = ("has_macro", "keys", "invalid", "check", "name")


class _MissingFunction(_CallFailed):
    def __init__(self, name: str):
        super().__init__(name)
        self.name = name


def _function(name: str, fresh_ok: bool = True) -> list:
    hit = _FRESH.get((DIR, name)) if fresh_ok else None
    if hit is not None:
        return hit
    path = os.path.join(DIR, f"{name}.mcfunction")
    try:
        st = os.stat(path)
    except FileNotFoundError:
        raise _MissingFunction(name) from None
    key = (st.st_mtime_ns, st.st_size)
    hit = _FUNCS.get(path)
    if hit is not None and hit[0] == key:
        _FRESH[(DIR, name)] = hit[1]
        return hit[1]
    with open(path, encoding='utf-8') as f:
        raw = _u16(f.read()).split('\n')
    entries = _Entries()
    entries.invalid = False
    pending = None
    keys = set()
    for l in raw:
        l = l.strip(_JAVA_TRIM)
        if not l:
            continue
        if l.startswith('#'):
            m = _MARKER_RE.match(l)
            if m:
                pending = (m.group(1), int(m.group(2)))
            continue
        is_macro = l.startswith('$')
        if is_macro:
            holes = _template(l)
            keys.update(holes[1::2])
            # `$` without a `$(key)`, or a `$(` that is not one.
            if len(holes) == 1 or any('$(' in s for s in holes[::2]):
                entries.invalid = True
        # Static op: the line as run without macros (`$` dropped).
        try:
            op = _compile_dispatch(l[1:] if is_macro else l)
            shape = _cost_shape(l[1:] if is_macro else l)
        except _Unparsable:
            if not is_macro:
                entries.invalid = True
            op, shape = _op_unparsable, (0, _T_CMD, ())
        entries.append((l, pending, op, is_macro) + shape)
        pending = None
    entries.has_macro = any(e[3] for e in entries)
    entries.keys = tuple(sorted(keys))
    entries.check = entries.has_macro or entries.invalid
    entries.name = name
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
    filled = iter(_check_args(entries, macros))
    _charge_call(world, name)
    tr.enter(world, name, depth)
    try:
        for idx, (line, marker, op, is_macro, stages, kind, gates) \
                in enumerate(entries):
            if is_macro:
                line, op, (stages, kind, gates) = next(filled)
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
        world.fn_result = None
    except _ReturnFromFunction as r:
        world.fn_result = r.result
    except _ChainLimit as e:
        e.stack.append(name)
        raise
    finally:
        tr.exit(world, name, depth)


def _check_args(entries, macros) -> list:
    """The macro lines of a function about to be called, substituted:
    (text, op, cost shape) each. A macro function needs `with` arguments
    holding every `$(key)` it uses, and every line must still parse once
    they are substituted; otherwise the call fails before it starts (costs
    nothing). A file with a line vanilla cannot parse fails to load:
    calling it is like calling a missing function."""
    if entries.invalid:
        raise _MissingFunction(entries.name)
    if not entries.has_macro:
        return []
    if macros is None:
        raise _CallFailed()
    for k in entries.keys:
        if k not in macros:
            raise _CallFailed()
    out = []
    for e in entries:
        if e[3]:
            line = _apply_macros(e[0], macros)
            if _unparsable(line):
                raise _CallFailed()
            out.append((line, _compile_dispatch(line), _cost_shape(line)))
    return out


def _unparsable(text: str) -> bool:
    """Whether vanilla rejects the command, as far as the sim can tell."""
    if text in _OPS:
        return False
    try:
        _compile_dispatch(text)
        return False
    except _Unparsable:
        _BAD.add(text)
        return True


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
        world.gametime += 1
        world.chain_count = 0
        world.chain_overrun = False
        world.fn_result = None
        try:
            _run_body(world, name, depth, macros)
        except _MissingFunction as e:
            if e.name == name and not os.path.exists(
                    os.path.join(DIR, f"{name}.mcfunction")):
                # a harness typo: keep it loud
                raise FileNotFoundError(
                    f"no function {name} in {DIR}") from None
        except _CallFailed:
            # `/function` of a macro function without (all) its arguments
            # fails before it starts: nothing runs, nothing is charged.
            pass
        except _ChainLimit as e:
            stack = list(reversed(e.stack)) or [name]   # outermost first
            world.chain_aborts.append(
                {"function": name, "at": stack[-1], "stack": stack,
                 "command": text(e.command), "limit": world.chain_limit})
            print(f"sim: maxCommandChainLength {world.chain_limit} exceeded "
                  f"running mcaml:{name} (in {stack[-1]}, before: "
                  f"{text(e.command)}); rest of the chain dropped, as vanilla "
                  f"does", file=sys.stderr)
        return
    _run_body(world, name, depth, macros)


def _run_body(world: World, name: str, depth: int,
              macros: dict | None) -> None:
    if TRACE is not None:
        _run_traced(world, name, depth, macros)
        return
    entries = _function(name)
    filled = iter(_check_args(entries, macros)) if entries.check else None
    limit = world.chain_limit
    _charge_call(world, name)
    try:
        for line, _marker, op, is_macro, stages, kind, gates in entries:
            if is_macro:
                line, op, (stages, kind, gates) = next(filled)
            try:
                if kind == _T_CALL:
                    # The callee charges its invocation (a forking chain
                    # is shaped as a call: it charges its terminal runs).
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
    except _ReturnFromFunction as r:
        world.fn_result = r.result
        return
    except _ChainLimit as e:
        e.stack.append(name)
        raise
    world.fn_result = None
