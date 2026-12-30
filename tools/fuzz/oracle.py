"""Reference evaluator for fuzzer programs (mcast trees).

Models MCaml's intended semantics directly in Python: int32 wrap on every
arithmetic result, floor `/` and `%`, `&&`/`||` strict but for a right side that
may stop the program or print, left-to-right
evaluation, refs (one-element lists), records and arrays by reference,
`for i = lo to hi` exclusive of hi with bounds evaluated once, Q16.16
floats as wrapped ints with the codegen's `*.` / `/.` rounding.

run(prog, entry, args) -> (ret, says, globals) or raises Budget when the
program does more work than the fuzzer wants to simulate.
"""
import sys


class Budget(Exception):
    pass


def wrap(n):
    n &= 0xFFFFFFFF
    return n - (1 << 32) if n & 0x80000000 else n


def fdiv(a, b):
    return wrap(a // b)


def fmod(a, b):
    return wrap(a % b)


class Closure:
    def __init__(self, params, body, env):
        self.params, self.body, self.env = params, body, env


class Partial:
    def __init__(self, fname, supplied):
        self.fname, self.supplied = fname, supplied


# May stop the program or print: `&&` and `||` skip such a right side.
ACTS = {"print", "sget"}
ACTING_FUNS = {"String.sub", "String.make", "Char.chr"}


def acting_funcs(prog):
    """The test whether an expression may act (short_circuit.ml)."""
    bodies = {f.name: f.body for f in prog.funcs}
    for f in prog.funcs:
        for n in f.body.walk():
            if n.k == "letfn":
                bodies[n.a[0]] = n.c[0]
    acting = set()

    def direct(n):
        return n.k in ACTS or n.k == "strop" and n.a[0] in ACTING_FUNS
    if not any(direct(n) for b in bodies.values() for n in b.walk()):
        return lambda n: False

    def may(e):
        for n in e.walk():
            if direct(n):
                return True
            if n.k in ("call", "pa", "callv") and n.a[0] in acting:
                return True
            if n.k == "var" and n.a[0] in acting:
                return True
            if n.k == "callv" and n.a[0] not in bodies:
                return True
            if n.k == "callf":
                return True
        return False
    while True:
        more = {f for f, b in bodies.items() if f not in acting and may(b)}
        if not more:
            break
        acting |= more
    return may


def show(x, hole):
    if hole == "b":
        return "true" if x else "false"
    return str(x)


def fill(fmt, args):
    """printf's text."""
    out, args, i = "", list(args), 0
    while i < len(fmt):
        if fmt[i] == "%":
            i += 1
            out += "%" if fmt[i] == "%" else show(args.pop(0), fmt[i])
        else:
            out += fmt[i]
        i += 1
    return out


class Eval:
    def __init__(self, prog, budget=200_000):
        self.p = prog
        self.chat = ""
        self.may_act = acting_funcs(prog)
        self.lazy = {}
        self.funcs = {f.name: f for f in prog.funcs}
        self.globals = {n: [wrap(x) for x in v] for n, v in prog.globals}
        self.says = []
        self.steps = 0
        self.budget = budget
        self.rec_fields = {n: [f for f, _ in fs] for n, fs in prog.recs}

    def tick(self):
        self.steps += 1
        if self.steps > self.budget:
            raise Budget()

    def lookup(self, env, name):
        if name in env:
            return env[name]
        return self.globals[name]

    def call(self, fname, args):
        self.tick()
        f = self.funcs[fname]
        env = {pn: a for (pn, _), a in zip(f.params, args)}
        return self.ev(f.body, env)

    def apply(self, fv, args):
        self.tick()
        if isinstance(fv, Closure):
            env = dict(fv.env)
            env.update(zip(fv.params, args))
            return self.ev(fv.body, env)
        return self.call(fv.fname, list(fv.supplied) + list(args))

    def ev(self, n, env):
        k, a, c = n.k, n.a, n.c
        E = self.ev
        if k == "int":
            return wrap(a[0])
        if k == "bool":
            return a[0]
        if k == "float":
            return wrap(round(a[0] * 65536))
        if k == "conv":
            x = E(c[0], env)
            return wrap(x * 65536) if a[0] == "to_float" else fdiv(x, 65536)
        if k == "unit":
            return None
        if k == "var":
            return self.lookup(env, a[0])
        if k in ("str", "chr"):
            return a[0]
        if k == "sget":
            s, i = E(c[0], env), E(c[1], env)
            if not 0 <= i < len(s):
                raise IndexError(f"{s!r}.[{i}]")
            return s[i]
        if k == "parse":
            s, d = E(c[0], env), None
            if s.lstrip("-").isdigit() and s.isascii() and s.count("-") == s.startswith("-"):
                return int(s)
            return E(c[1], env)
        if k == "sprintf":
            return self.small(fill(a[0], [E(x, env) for x in c]))
        if k == "print":
            xs = [E(x, env) for x in c]
            fmt = {"print_string": "%s", "print_int": "%d", "print_char": "%c",
                   "print_endline": "%s\n", "print_newline": "\n"}.get(a[0], a[0])
            self.chat += fill(fmt, xs)
            return None
        if k == "strop":
            return self.strop(a[0], [E(x, env) for x in c])
        if k == "bin" and a[0] in ("&&", "||"):
            x = bool(E(c[0], env))
            if id(n) not in self.lazy:
                self.lazy[id(n)] = self.may_act(c[1])
            if self.lazy[id(n)] and x == (a[0] == "||"):
                return x
            y = bool(E(c[1], env))
            return x and y if a[0] == "&&" else x or y
        if k == "bin":
            x = E(c[0], env)
            y = E(c[1], env)
            op = a[0]
            if op == "+":
                return wrap(x + y)
            if op == "-":
                return wrap(x - y)
            if op == "*":
                return wrap(x * y)
            if op == "/":
                return fdiv(x, y)
            if op == "%":
                return fmod(x, y)
            if op == "+.":
                return wrap(x + y)
            if op == "-.":
                return wrap(x - y)
            if op == "*.":
                # codegen_helpers N6: pre-shift both operands (floor) by 256
                return wrap(fdiv(x, 256) * fdiv(y, 256))
            if op == "/.":
                # N7: ((a*256)/b)*256, wrapping at each multiply
                return wrap(fdiv(wrap(x * 256), y) * 256)
            if op == "<":
                return x < y
            if op == "<=":
                return x <= y
            if op == ">":
                return x > y
            if op == ">=":
                return x >= y
            if op == "=":
                return x == y
            if op == "!=":
                return x != y
            if op == "^":
                return self.small(x + y)
            raise ValueError(op)
        if k == "if":
            return E(c[1], env) if E(c[0], env) else E(c[2], env)
        if k in ("let", "letfn"):
            v = E(c[0], env)
            env2 = dict(env)
            env2[a[0]] = v
            return E(c[1], env2)
        if k == "letref":
            v = E(c[0], env)
            env2 = dict(env)
            env2[a[0]] = [v]
            return E(c[1], env2)
        if k in ("letarr", "letmat"):
            vals = [E(x, env) for x in c[:-1]]
            if k == "letmat":
                cols = a[2]
                vals = [vals[i:i + cols] for i in range(0, len(vals), cols)]
            env2 = dict(env)
            env2[a[0]] = vals
            return E(c[-1], env2)
        if k == "seq":
            r = None
            for x in c:
                r = E(x, env)
            return r
        if k == "say":
            self.says.append(a[0])
            return None
        if k == "call":
            args = [E(x, env) for x in c]
            return self.call(a[0], args)
        if k == "deref":
            return self.lookup(env, a[0])[0]
        if k == "newref":
            return [E(c[0], env)]
        if k == "arrlit":
            return [E(x, env) for x in c]
        if k == "mrow":
            return self.lookup(env, a[0])[E(c[0], env)]
        if k == "mrset":
            i = E(c[0], env)
            v = E(c[1], env)
            self.lookup(env, a[0])[i] = v
            return None
        if k == "fset":
            v = E(c[0], env)
            self.lookup(env, a[0])[1][a[1]] = v
            return None
        if k == "assign":
            v = E(c[0], env)
            self.lookup(env, a[0])[0] = v
            return None
        if k == "letheap":
            n = E(c[0], env)
            x = E(c[1], env)
            env2 = dict(env)
            env2[a[0]] = [x] * n
            return E(c[2], env2)
        if k == "alen":
            return len(self.lookup(env, a[0]))
        if k == "aget":
            i = E(c[0], env)
            arr = self.lookup(env, a[0])
            if not 0 <= i < len(arr):
                raise IndexError(f"{a[0]}[{i}]")
            return arr[i]
        if k == "aset":
            i = E(c[0], env)
            v = E(c[1], env)
            arr = self.lookup(env, a[0])
            if not 0 <= i < len(arr):
                raise IndexError(f"{a[0]}[{i}]")
            arr[i] = v
            return None
        if k == "mget":
            i = E(c[0], env)
            j = E(c[1], env)
            return self.lookup(env, a[0])[i][j]
        if k == "mset":
            i = E(c[0], env)
            j = E(c[1], env)
            v = E(c[2], env)
            self.lookup(env, a[0])[i][j] = v
            return None
        if k == "for":
            lo = E(c[0], env)
            hi = E(c[1], env)
            for i in range(lo, hi):
                self.tick()
                env2 = dict(env)
                env2[a[0]] = i
                E(c[2], env2)
            return None
        if k == "ctor":
            return (a[0], tuple(E(x, env) for x in c))
        if k == "tuple":
            return tuple(E(x, env) for x in c)
        if k == "record":
            vals = {f: E(x, env) for f, x in zip(a, c)}
            return ("rec", vals)
        if k == "field":
            return E(c[0], env)[1][a[0]]
        if k == "callf":
            fv = E(c[0], env)[1][a[0]]
            return self.apply(fv, [E(x, env) for x in c[1:]])
        if k == "nil":
            return ()
        if k == "cons":
            h = E(c[0], env)
            t = E(c[1], env)
            return (h,) + t
        if k == "lam":
            return Closure(list(a), c[0], dict(env))
        if k == "pa":
            return Partial(a[0], [E(x, env) for x in c])
        if k == "callv":
            fv = self.lookup(env, a[0])
            args = [E(x, env) for x in c]
            return self.apply(fv, args)
        if k == "match":
            v = E(c[0], env)
            for pat, body in zip(a, c[1:]):
                b = {}
                if self.pmatch(pat, v, b):
                    env2 = dict(env)
                    env2.update(b)
                    return E(body, env2)
            raise RuntimeError("match failure")
        raise ValueError(k)

    def small(self, s):
        if len(s) > 5000:
            raise Budget()
        return s

    def strop(self, f, xs):
        if f == "String.length":
            return len(xs[0])
        if f == "String.sub":
            s, i, n = xs
            if i < 0 or n < 0 or i + n > len(s):
                raise IndexError(f"String.sub {xs}")
            return s[i:i + n]
        if f == "String.make":
            return self.small(xs[1] * xs[0])
        if f == "String.concat":
            return self.small(xs[0].join(xs[1]))
        if f == "Char.code":
            return ord(xs[0])
        if f == "Char.chr":
            return chr(xs[0])
        if f == "string_of_int":
            return str(xs[0])
        if f == "string_of_bool":
            return show(xs[0], "b")
        if f == "compare":
            return (xs[0] > xs[1]) - (xs[0] < xs[1])
        raise ValueError(f)

    def pmatch(self, p, v, b):
        tag = p[0]
        if tag == "w":
            return True
        if tag == "v":
            b[p[1]] = v
            return True
        if tag in ("i", "s", "ch"):
            return v == p[1]
        if tag == "c":
            if v[0] != p[1]:
                return False
            return all(self.pmatch(sp, sv, b) for sp, sv in zip(p[2], v[1]))
        if tag == "tup":
            return all(self.pmatch(sp, sv, b) for sp, sv in zip(p[1], v))
        if tag == "rec":
            return all(self.pmatch(sp, v[1][f], b) for f, sp in p[1])
        if tag == "nil":
            return v == ()
        if tag == "cons":
            return len(v) > 0 and self.pmatch(p[1], v[0], b) and self.pmatch(p[2], v[1:], b)
        raise ValueError(p)


def run(prog, entry, args, budget=200_000):
    sys.setrecursionlimit(20000)
    ev = Eval(prog, budget)
    ret = ev.call(entry, [wrap(x) for x in args])
    if isinstance(ret, bool):
        ret = int(ret)
    return (ret, ev.says, {n: list(v) for n, v in ev.globals.items()}, ev.steps,
            ev.chat)
