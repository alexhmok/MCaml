"""Seed-deterministic generator of random well-typed MCaml programs.

Everything it emits must compile; a compile *error* on a generated program
is a generator bug (a crash / internal error is a finding). Programs stay
inside the language's documented limits:

  * calls end: a function only calls functions defined before it, and a
    function value made in a function only targets earlier ones; only
    lambdas (which call no named function) go into data, and no function
    goes into a ref or a mutable field.
  * refs, records with mutable fields and arrays are ordinary values: they
    are passed, returned, named again, stored and captured. Aliases are
    what the compiler's choice between a fixed slot and the heap must get
    right, and so is a function entered again through a function value.
  * the length of an array is part of its type here, so that indexes stay
    in range.
  * every loop and recursion is bounded: fuel / trip-count arguments are
    reduced with `% k` (floor mod, so 0..k-1) at every call site, data
    recursion walks finite generated values.
  * no division by zero: divisors are nonzero literals or `(e % 5 + 6)`.
  * the right side of `&&` / `||` often stores, prints or calls, which must
    happen only if it decides the result.
  * half the programs (by seed) also use strings and chars. Positions are
    always inside the string, and no string holds a newline: only a
    print's own text ends a line, as in the chat.
"""
import random

from mcast import Node, Func, Program, OPT_CTORS, adt_of

INT_EDGE = [0, 1, -1, 2, 3, 7, 100, -100, 65535, 65536, -65536,
            2147483647, -2147483648, 2147483646, -2147483647, 1 << 20]


def is_fn(t):
    return isinstance(t, tuple) and t[0] == "fn"


def is_ref(t):
    return isinstance(t, tuple) and t[0] == "ref"


def is_array(t):
    return isinstance(t, tuple) and t[0] == "array"


def bound(v, t):
    """Env entry of a variable v of type t."""
    if is_array(t):
        return (v, ("arr", t[1]), "heap")
    return (v, t, "fn" if is_fn(t) else "ref" if is_ref(t) else "val")


TEXT_CHARS = "aabbc Z09-\"\\'$({[%/\u00e9"
TEXTS = ["", "", "a", "ab", "abc", "a b", "\"", "\\", "\\\"x", "12", "-7", "0",
         "$(h0)", "run function mcaml:f", "if", "don't", "{s:\"\"}", "\u00e9t\u00e9"]


class Gen:
    def __init__(self, seed, size=1.0):
        self.rng = random.Random(seed)
        # a separate generator: programs without text stay as they were
        self.text = random.Random(seed * 31 + 5).random() < 0.5
        self.size = size
        self.p = Program()
        self.ctr = 0
        self.say_ctr = 0
        # per-function call-argument bounds: fname -> [modulus or None]
        self.bounds = {}
        self.fidx = 0

    # --- helpers -----------------------------------------------------------
    def fresh(self, pfx="v"):
        self.ctr += 1
        return f"{pfx}{self.ctr}"

    def chance(self, p):
        return self.rng.random() < p

    def pick(self, xs):
        return self.rng.choice(xs)

    def int_lit(self):
        r = self.rng.random()
        if r < 0.6:
            return self.rng.randint(-5, 12)
        if r < 0.85:
            return self.rng.randint(-1000, 1000)
        return self.pick(INT_EDGE)

    # --- declarations ------------------------------------------------------
    def gen_decls(self):
        p = self.p
        for _ in range(self.rng.randint(0, 2)):
            name = self.fresh("t")
            ctors = []
            n = self.rng.randint(2, 4)
            rec_used = False
            for i in range(n):
                cn = self.fresh("C")
                fts = []
                if i > 0 or self.chance(0.4):
                    for _ in range(self.rng.randint(0 if i > 0 else 1, 3)):
                        r = self.rng.random()
                        if r < 0.55:
                            fts.append("int")
                        elif r < 0.7:
                            fts.append("bool")
                        elif r < 0.78:
                            fts.append(("tup", ("int", "int")))
                        elif r < 0.86:
                            fts.append(("fn", self.pick([1, 1, 2])))
                        elif i > 0 and not (rec_used and r < 0.9):
                            fts.append(("adt", name))
                            rec_used = True
                        else:
                            fts.append(self.pick(["int", ("ref", "int"), ("array", 2)]))
                ctors.append((cn, [self.field_type(t) for t in fts]))
            # need a non-recursive ctor to terminate value generation
            if all(("adt", name) in fts for _, fts in ctors):
                ctors[0] = (ctors[0][0], [])
            p.adts.append((name, ctors))
        p.use_opt = self.chance(0.4)
        if self.chance(0.5):
            name = self.fresh("r")
            fs = [(self.fresh("fd"),
                   self.pick(["int", "int", "bool", ("fn", 1), ("fn", 2),
                              ("ref", "int"), ("array", 2)]))
                  for _ in range(self.rng.randint(2, 4))]
            fs = [(f, self.field_type(t)) for f, t in fs]
            p.muts |= {f for f, t in fs if not is_fn(t) and self.chance(0.6)}
            p.recs.append((name, fs))
        for _ in range(self.rng.randint(0, 2)):
            n = self.pick([1, 2, 3, 4, 5, 8])
            p.globals.append((self.fresh("g"), [self.int_lit() for _ in range(n)]))

    def field_type(self, t):
        """[t], or a text type now and then."""
        if self.text and t in ("int", "bool") and self.chance(0.3):
            return self.pick(["string", "string", "char"])
        return t

    def text_lit(self):
        if self.chance(0.5):
            return self.pick(TEXTS)
        return "".join(self.pick(TEXT_CHARS)
                       for _ in range(self.rng.randint(0, 6)))

    def float_lit(self):
        return self.rng.randint(-64, 64) / self.pick([1, 2, 4, 8])

    def data_types(self):
        ts = ["int", "int", "int", "bool", "list", "float"]
        if self.text:
            ts += ["string", "string", "string", "char"]
        ts += [("adt", n) for n, _ in self.p.adts]
        if self.p.use_opt:
            ts.append(("opt",))
        ts += [("rec", n, fs[0][1]) for n, fs in self.p.recs]
        ts += [("tup", ("int", "int")), ("tup", ("int", "bool", "int"))]
        if self.chance(0.3):
            ts.append(("tup", (("fn", 1), "int")))
        ts += [("ref", "int"), ("ref", self.pick(["int", "bool", "list"] + ["string"] * self.text)),
               ("array", self.pick([1, 2, 3, 4]))]
        if self.chance(0.3):
            ts.append(("tup", (("ref", "int"), ("array", 2))))
        return ts

    # --- function table ----------------------------------------------------
    def callable_funcs(self, ret):
        """Functions callable from the current one returning `ret`."""
        out = []
        for i, f in enumerate(self.p.funcs[:self.fidx]):
            if f.kind == "entry":
                continue
            if f.ret == ret:
                out.append(f)
        return out

    # --- programs ----------------------------------------------------------
    def program(self):
        self.gen_decls()
        p = self.p
        nfun = max(1, int(self.rng.randint(2, 7) * self.size))
        # structural walkers for recursive ADTs and lists
        for name, ctors in p.adts:
            if any(("adt", name) in fts for _, fts in ctors) and self.chance(0.8):
                self.add_walker(("adt", name))
        if self.chance(0.6):
            self.add_list_walker()
        for _ in range(nfun):
            r = self.rng.random()
            if r < 0.5:
                self.add_plain()
            elif r < 0.65:
                self.add_fuel_rec()
            elif r < 0.8:
                self.add_tail_loop()
            elif r < 0.86:
                self.add_reentry()
            elif r < 0.9:
                self.add_factory()
            else:
                self.add_mutual()
        for _ in range(self.rng.randint(1, 2)):
            self.add_entry()
        return p

    def begin(self, f, bounds=None):
        self.fidx = len(self.p.funcs)
        self.bounds[f.name] = bounds or [None] * len(f.params)

    def add_func(self, f):
        self.p.funcs.append(f)

    def add_walker(self, t):
        name = self.fresh("w")
        x = self.fresh("x")
        f = Func(name, [(x, t)], "int", None, "walk")
        self.begin(f)
        self.add_func(f)
        ctx = Ctx(self, f)
        ctx.env.append((x, t, "val"))
        cs = self.p.adt(adt_of(t))
        pats, bodies = [], []
        for cn, fts in cs:
            sub = ctx.child()
            ps = []
            rec_calls = []
            for ft in fts:
                v = self.fresh("y")
                ps.append(("v", v))
                if ft == t:
                    rec_calls.append(Node("call", "int", (name,), [Node("var", t, (v,))]))
                else:
                    sub.env.append(bound(v, ft))
            body = sub.expr("int", 2)
            for rc in rec_calls:
                body = Node("bin", "int", (self.pick(["+", "-", "*"]),), [body, rc])
            pats.append(("c", cn, ps))
            bodies.append(body)
        f.body = Node("match", "int", pats, [Node("var", t, (x,))] + bodies)

    def add_list_walker(self):
        name = self.fresh("w")
        l = self.fresh("l")
        tail = self.chance(0.5)
        params = [(l, "list")]
        acc = None
        if tail:
            acc = self.fresh("acc")
            params.append((acc, "int"))
        f = Func(name, params, "int", None, "walk")
        self.begin(f)
        self.add_func(f)
        ctx = Ctx(self, f)
        h, t = self.fresh("h"), self.fresh("tl")
        if tail:
            ctx.env.append((acc, "int", "val"))
            nil = Node("var", "int", (acc,))
            sub = ctx.child()
            sub.env.append((h, "int", "val"))
            nacc = sub.expr("int", 2)
            cons = Node("call", "int", (name,), [Node("var", "list", (t,)), nacc])
        else:
            nil = ctx.expr("int", 1)
            sub = ctx.child()
            sub.env.append((h, "int", "val"))
            cons = Node("bin", "int", (self.pick(["+", "-"]),),
                        [sub.expr("int", 2),
                         Node("call", "int", (name,), [Node("var", "list", (t,))])])
        f.body = Node("match", "int", [("nil",), ("cons", ("v", h), ("v", t))],
                      [Node("var", "list", (l,)), nil, cons])

    def rand_params(self, n, allow_arr=True, allow_fn=True):
        ps = []
        for _ in range(n):
            r = self.rng.random()
            if r < 0.55:
                t = "int"
            elif r < 0.62:
                t = "bool"
            elif r < 0.72 and allow_arr:
                t = self.pick([("arr", self.pick([2, 3, 4, 5, 8])), ("mat", 2, 2),
                               ("mat", 2, 3)])
            elif r < 0.8 and allow_fn:
                t = ("fn", self.pick([1, 1, 2]))
            else:
                t = self.pick(self.data_types())
            ps.append((self.fresh("a"), t))
        return ps

    def add_plain(self):
        name = self.fresh("f")
        params = self.rand_params(self.rng.randint(0, 3))
        r = self.rng.random()
        if r < 0.55:
            ret = "int"
        elif r < 0.65:
            ret = "bool"
        elif r < 0.75:
            ret = "unit"
        else:
            ret = self.pick(self.data_types())
        f = Func(name, params, ret, None, "plain")
        self.begin(f)
        ctx = Ctx(self, f)
        for n, t in params:
            ctx.bind_param(n, t)
        cands = [g for g in self.p.funcs if g.kind != "entry"]
        self.rng.shuffle(cands)
        f.body = self.with_calls(ctx, cands[:self.rng.randint(0, 2)], ret, 4)
        self.add_func(f)

    def add_entry(self):
        name = self.fresh("main")
        params = [(f"p{i}", "int") for i in range(3)]
        f = Func(name, params, "int", None, "entry")
        self.begin(f)
        ctx = Ctx(self, f)
        for n, t in params:
            ctx.bind_param(n, t)
        # call most earlier functions so their code actually runs
        cands = [g for g in self.p.funcs if g.kind != "entry"]
        self.rng.shuffle(cands)
        f.body = self.with_calls(ctx, cands[:self.rng.randint(2, 5)], "int", 4)
        self.add_func(f)
        self.p.entries.append(name)

    def with_calls(self, ctx, callees, ret, d):
        """`let r1 = g1(..) in ... <body using r1..>` for each callee."""
        if not callees:
            return ctx.body(ret, d)
        g, rest = callees[0], callees[1:]
        node = ctx.call_to(g, d - 1)
        if node is None:
            return self.with_calls(ctx, rest, ret, d)
        sub = ctx.child()
        if g.ret == "unit":
            return Node("seq", ret, (), [node, self.with_calls(sub, rest, ret, d)])
        v = self.fresh("r")
        sub.env.append(bound(v, g.ret))
        return Node("let", ret, (v,), [node, self.with_calls(sub, rest, ret, d)])

    def add_fuel_rec(self):
        name = self.fresh("rc")
        n = self.fresh("n")
        params = [(n, "int")] + self.rand_params(self.rng.randint(1, 2), allow_fn=False)
        ret = self.pick(["int", "int", "int", "bool", "list"]
                        + ["string"] * (2 * self.text))
        f = Func(name, params, ret, None, "rec")
        self.begin(f, [5] + [None] * (len(params) - 1))
        self.add_func(f)
        ctx = Ctx(self, f)
        for pn, t in params:
            ctx.bind_param(pn, t)
        base = ctx.expr(ret, 2)
        ctx.selfcall = (f, Node("bin", "int", ("-",), [Node("var", "int", (n,)), Node("int", "int", (1,))]))
        ctx.selfcalls_left = self.pick([1, 1, 2])
        step = ctx.expr(ret, 3)
        if not ctx.used_self:
            # force at least one recursive call
            step = self.wrap_selfcall(ctx, ret, step)
        if self.chance(0.5):
            def again(c):
                args = [ctx.selfcall[1].copy()] + [
                    c.arg_for(t, None) for _, t in params[1:]]
                return None if None in args else Node("call", ret, (name,), args)
            if again(ctx) is not None:
                step = self.around(ctx, again, ret)
        cond = Node("bin", "bool", ("<=",), [Node("var", "int", (n,)), Node("int", "int", (0,))])
        f.body = Node("if", ret, (), [cond, base, step])

    def around(self, ctx, call, ret):
        """`let r = ref e in let k = <call> in .. !r .. k`: a ref or array
        in use while the function may be entered again. [call] makes the
        call from a context."""
        v, k = self.fresh(), self.fresh("k")
        sub = ctx.child()
        array = self.chance(0.4)
        held = "string" if ret == "string" and not array else "int"
        first = [ctx.expr(held, 1)]
        if array:
            first.append(ctx.leaf("int"))
            sub.env.append((v, ("arr", 2), "arr"))
            at = Node("int", "int", (self.rng.randint(0, 1),))
            read = Node("aget", "int", (v,), [at])
            write = lambda e: Node("aset", "unit", (v,), [at.copy(), e])
        else:
            sub.env.append((v, ("ref", held), "ref"))
            read = Node("deref", held, (v,))
            write = lambda e: Node("assign", "unit", (v,), [e])
        before = write(sub.expr(held, 1)) if self.chance(0.4) else None
        made = call(sub)
        sub.env.append((k, ret, "val"))
        kv = Node("var", ret, (k,))
        if ret == "int":
            end = Node("bin", "int", (self.pick(["+", "-"]),), [read, kv])
        elif ret == "bool":
            small = Node("bin", "bool", ("<",), [read, Node("int", "int", (3,))])
            end = Node("bin", "bool", (self.pick(["&&", "||"]),), [kv, small])
        elif ret == "string":
            if array:
                read = Node("strop", "string", ("string_of_int",), [read])
            end = Node("bin", "string", ("^",), [read, kv])
        else:
            end = Node("cons", "list", (), [read, kv])
        if self.chance(0.4):
            end = Node("seq", ret, (), [write(sub.expr(held, 1)), end])
        body = Node("let", ret, (k,), [made, end])
        if before is not None:
            body = Node("seq", ret, (), [before, body])
        return Node("letarr" if array else "letref", ret, (v,), first + [body])

    def add_reentry(self):
        """h f n calls f around a ref of its own; q calls h; u calls h with
        q, which so runs h inside h."""
        h, q, u = self.fresh("h"), self.fresh("f"), self.fresh("f")
        t = ("fn", 1)

        def define(name, params, body):
            f = Func(name, params, "int", None, "plain")
            self.begin(f)
            ctx = Ctx(self, f)
            for pn, pt in params:
                ctx.bind_param(pn, pt)
            f.body = body(ctx)
            self.add_func(f)

        fv, n, x, a, b = (self.fresh("a") for _ in range(5))
        define(h, [(fv, t), (n, "int")], lambda ctx: self.around(
            ctx, lambda c: Node("callv", "int", (fv,), [c.expr("int", 1)]), "int"))
        define(q, [(a, "int"), (b, "int")], lambda ctx: Node(
            "call", "int", (h,), [ctx.lambda_(t, 1), ctx.expr("int", 1)]))
        define(u, [(x, "int")], lambda ctx: self.around(ctx, lambda c: Node(
            "call", "int", (h,), [Node("pa", t, (q,), [c.expr("int", 1)]),
                                  c.expr("int", 1)]), "int"))

    def add_factory(self):
        """A function that returns a closure over a ref of its own, and one
        that uses two of them."""
        mk, use = self.fresh("mk"), self.fresh("f")
        n, r, y, a, b, x = (self.fresh("a") for _ in range(6))
        t = ("fn", 1)
        f = Func(mk, [(n, "int")], t, None, "plain")
        self.begin(f)
        ctx = Ctx(self, f)
        ctx.bind_param(n, "int")
        ctx.env.append((r, ("ref", "int"), "ref"))
        ctx.env.append((y, "int", "val"))
        ctx.in_lambda = True
        f.body = Node("letref", t, (r,), [Node("var", "int", (n,)), Node(
            "lam", t, (y,), [Node("seq", "int", (), [
                Node("assign", "unit", (r,), [ctx.expr("int", 2)]),
                Node("deref", "int", (r,))])])])
        self.add_func(f)
        g = Func(use, [(x, "int")], "int", None, "plain")
        self.begin(g)
        ctx = Ctx(self, g)
        ctx.bind_param(x, "int")
        call = lambda v: Node("callv", "int", (v,), [ctx.expr("int", 1)])
        make = lambda: Node("call", t, (mk,), [ctx.expr("int", 1)])
        total = Node("bin", "int", ("-",), [
            Node("bin", "int", ("+",), [call(a), call(b)]), call(a)])
        g.body = Node("letfn", "int", (a,), [make(), Node(
            "letfn", "int", (b,), [make(), total])])
        self.add_func(g)

    def wrap_selfcall(self, ctx, ret, step):
        f, dec = ctx.selfcall
        args = [dec.copy()] + [ctx.arg_for(t, bound=None) for _, t in f.params[1:]]
        call = Node("call", f.ret, (f.name,), args)
        if ret == "int":
            return Node("bin", "int", (self.pick(["+", "-", "*"]),), [step, call])
        if ret == "bool":
            return Node("bin", "bool", (self.pick(["&&", "||"]),), [step, call])
        if ret == "list":
            return Node("cons", "list", (), [ctx.expr("int", 1), call])
        if ret == "string":
            return Node("bin", "string", ("^",), [step, call])
        return call

    def add_tail_loop(self):
        name = self.fresh("lp")
        i, n, acc = self.fresh("i"), self.fresh("n"), self.fresh("acc")
        params = [(i, "int"), (n, "int"), (acc, "int")]
        extra = []
        if self.chance(0.6):
            extra.append((self.fresh("a"), ("arr", self.pick([3, 4, 5, 8]))))
        if self.chance(0.4):
            extra.append((self.fresh("a"), "int"))
        params += extra
        f = Func(name, params, "int", None, "loop")
        self.begin(f, [4, 10, None] + [None] * len(extra))
        self.add_func(f)
        # Per-iteration refs / array literals are what LICM looks at.
        ctx = Ctx(self, f)
        for pn, t in params:
            ctx.bind_param(pn, t)
        I = Node("var", "int", (i,))
        # derived induction variables feed array indexes (strength reduction)
        nacc = ctx.expr("int", 3)
        for pn, t in extra:
            if isinstance(t, tuple) and t[0] == "arr" and self.chance(0.8):
                stride = self.pick([1, 2, 3, 4])
                base = self.rng.randint(0, 3)
                idx = Node("bin", "int", ("%",), [
                    Node("bin", "int", ("+",), [
                        Node("bin", "int", ("*",), [I, Node("int", "int", (stride,))]),
                        Node("int", "int", (base,))]),
                    Node("int", "int", (t[1],))])
                nacc = Node("bin", "int", ("+",), [nacc, Node("aget", "int", (pn,), [idx])])
        nacc = Node("bin", "int", (self.pick(["+", "-"]),), [Node("var", "int", (acc,)), nacc])
        args = [Node("bin", "int", ("+",), [I, Node("int", "int", (1,))]),
                Node("var", "int", (n,)), nacc] + [Node("var", t, (pn,)) for pn, t in extra]
        rec = Node("call", "int", (name,), args)
        if self.chance(0.3):
            rec = Node("seq", "int", (), [ctx.stmt(2), rec])
        exit_ = Node("var", "int", (acc,))
        if self.chance(0.5):
            cond = Node("bin", "bool", (">=",), [I, Node("var", "int", (n,))])
            f.body = Node("if", "int", (), [cond, exit_, rec])
        else:
            cond = Node("bin", "bool", ("<",), [I, Node("var", "int", (n,))])
            f.body = Node("if", "int", (), [cond, rec, exit_])

    def add_mutual(self):
        na, nb = self.fresh("ma"), self.fresh("mb")
        ret = self.pick(["int", "int", "bool"])
        fa = Func(na, [(self.fresh("n"), "int"), (self.fresh("x"), "int")], ret, None, "mutual")
        fb = Func(nb, [(self.fresh("n"), "int"), (self.fresh("x"), "int")], ret, None, "mutual")
        self.begin(fa, [6, None])
        self.bounds[nb] = [6, None]
        self.add_func(fa)
        self.add_func(fb)
        for f, other in ((fa, fb), (fb, fa)):
            ctx = Ctx(self, f)
            for pn, t in f.params:
                ctx.bind_param(pn, t)
            n = f.params[0][0]
            base = ctx.expr(ret, 2)
            dec = Node("bin", "int", ("-",), [Node("var", "int", (n,)), Node("int", "int", (1,))])
            call = Node("call", ret, (other.name,), [dec, ctx.expr("int", 2)])
            if self.chance(0.3):
                step = self.around(ctx, lambda c: Node(
                    "call", ret, (other.name,), [dec, c.expr("int", 1)]), ret)
            elif self.chance(0.5):
                step = call                                   # tail
            elif ret == "int":
                step = Node("bin", "int", (self.pick(["+", "-", "*"]),), [ctx.expr("int", 2), call])
            else:
                step = Node("bin", "bool", (self.pick(["&&", "||"]),), [ctx.expr("bool", 1), call])
            cond = Node("bin", "bool", ("<=",), [Node("var", "int", (n,)), Node("int", "int", (0,))])
            f.body = Node("if", ret, (), [cond, base, step])
        self.fidx = len(self.p.funcs)


class Ctx:
    """Generation context for one function body (plus lexical env)."""

    def __init__(self, g, f):
        self.g = g
        self.f = f
        self.env = []               # (name, type, kind) kind: val|ref|arr|heap|fn|loop
        self.loop_depth = 0
        self.ranges = {}            # loop var -> (lo, hi) when constant
        self.selfcall = None
        self.selfcalls_left = 0
        self.used_self = False
        self.in_lambda = False

    def child(self):
        c = Ctx.__new__(Ctx)
        c.__dict__.update(self.__dict__)
        c.env = list(self.env)
        c.ranges = dict(self.ranges)
        return c

    def bind_param(self, n, t):
        if isinstance(t, tuple) and t[0] in ("arr", "mat"):
            self.env.append((n, t, "arr"))
        else:
            self.env.append(bound(n, t))

    def vars_of(self, t, kind="val"):
        return [n for n, tt, k in self.env if tt == t and k == kind]

    def loopvars(self):
        return [n for n, tt, k in self.env if k == "loop"]

    # ---- expressions -------------------------------------------------------
    def body(self, t, d):
        """Function body: optional statements, then a value of type t."""
        g = self.g
        if t == "unit":
            return self.stmt_block(d, g.rng.randint(1, 4))
        if g.chance(0.6):
            stmts = [self.stmt(d - 1) for _ in range(g.rng.randint(1, 3))]
            return Node("seq", t, (), stmts + [self.expr(t, d)])
        return self.expr(t, d)

    def stmt_block(self, d, n):
        if n == 1:
            return self.stmt(d)
        return Node("seq", "unit", (), [self.stmt(d) for _ in range(n)])

    def expr(self, t, d):
        g = self.g
        if d <= 0:
            return self.leaf(t)
        if t == "unit":
            return self.stmt(d)
        r = g.rng.random()
        # generic forms first
        if r < 0.07:
            return self.if_(t, d)
        if r < 0.14:
            return self.let_(t, d)
        if r < 0.22:
            c = self.call(t, d)
            if c is not None:
                return c
        if r < 0.28:
            m = self.match(t, d)
            if m is not None:
                return m
        if r >= 0.97 and not self.in_lambda:
            return self.letheap(t, d)
        if r < 0.31 and not self.in_lambda:
            return self.letstate(t, d)
        if r < 0.33 and not self.in_lambda:
            return Node("seq", t, (), [self.stmt(d - 1), self.expr(t, d - 1)])
        if r < 0.35 and self.selfcall and self.selfcalls_left > 0 and t == self.selfcall[0].ret:
            return self.selfcall_node(d)
        if t == "int":
            return self.int_expr(d)
        if t == "bool":
            return self.bool_expr(d)
        if t == "float":
            return self.float_expr(d)
        if t == "string":
            return self.string_expr(d)
        if t == "char":
            return self.char_expr(d)
        if t == "list":
            if g.chance(0.6):
                return Node("cons", "list", (), [self.expr("int", d - 1), self.expr("list", d - 1)])
            return self.leaf(t)
        if t[0] in ("adt", "opt"):
            return self.ctor(t, d)
        if t[0] == "rec":
            fs = g.p.rec(t[1])
            order = list(fs)
            if g.chance(0.3):
                g.rng.shuffle(order)
            return Node("record", t, [fn for fn, _ in order],
                        [self.expr(ft, d - 1) for _, ft in order])
        if t[0] == "tup":
            return Node("tuple", t, (), [self.expr(x, d - 1) for x in t[1]])
        if is_fn(t):
            return self.stored_fn(t, d)
        if is_ref(t) and g.chance(0.4):
            return Node("newref", t, (), [self.expr(t[1], d - 1)])
        if is_array(t) and g.chance(0.4):
            return Node("arrlit", t, (), [self.expr("int", d - 2) for _ in range(t[1])])
        return self.leaf(t)

    def selfcall_node(self, d):
        f, dec = self.selfcall
        self.selfcalls_left -= 1
        self.used_self = True
        args = [dec.copy()] + [self.arg_for(t, None, d - 1) for _, t in f.params[1:]]
        return Node("call", f.ret, (f.name,), args)

    def leaf(self, t):
        g = self.g
        if t == "int":
            opts = self.vars_of("int") + self.loopvars()
            r = g.rng.random()
            if opts and r < 0.55:
                return Node("var", "int", (g.pick(opts),))
            refs = self.vars_of(("ref", "int"), "ref")
            if refs and r < 0.7:
                return Node("deref", "int", (g.pick(refs),))
            arrs = self.arrays()
            if arrs and r < 0.8:
                return self.aread(g.pick(arrs), 0)
            return Node("int", "int", (g.int_lit(),))
        if t == "bool":
            opts = self.vars_of("bool")
            r = g.rng.random()
            if opts and r < 0.5:
                return Node("var", "bool", (g.pick(opts),))
            refs = self.vars_of(("ref", "bool"), "ref")
            if refs and r < 0.65:
                return Node("deref", "bool", (g.pick(refs),))
            if r < 0.85:
                ints = self.vars_of("int") + self.loopvars()
                if ints:
                    return Node("bin", "bool", (g.pick(["<", "=", ">="]),),
                                [Node("var", "int", (g.pick(ints),)), Node("int", "int", (g.rng.randint(-2, 5),))])
            return Node("bool", "bool", (g.chance(0.5),))
        if t == "float":
            opts = self.vars_of("float")
            if opts and g.chance(0.5):
                return Node("var", "float", (g.pick(opts),))
            return Node("float", "float", (g.float_lit(),))
        if t in ("string", "char"):
            opts = self.vars_of(t)
            if opts and g.chance(0.5):
                return Node("var", t, (g.pick(opts),))
            refs = self.vars_of(("ref", t), "ref")
            if refs and g.chance(0.4):
                return Node("deref", t, (g.pick(refs),))
            return (Node("str", t, (g.text_lit(),)) if t == "string"
                    else Node("chr", t, (g.pick(TEXT_CHARS),)))
        if t == "unit":
            if g.chance(0.5) and not self.in_lambda:
                return self.say()
            return Node("unit", "unit")
        if is_array(t):
            return self.array_leaf(t)
        opts = self.vars_of(t, "ref" if is_ref(t) else "val")
        if opts and g.chance(0.6):
            return Node("var", t, (g.pick(opts),))
        if is_ref(t):
            return self.field_of(t) or Node("newref", t, (), [self.leaf(t[1])])
        if t == "list":
            refs = self.vars_of(("ref", "list"), "ref")
            if refs and g.chance(0.5):
                return Node("deref", "list", (g.pick(refs),))
        if t == "list":
            if g.chance(0.5):
                return Node("nil", "list")
            return Node("cons", "list", (), [self.leaf("int"), Node("nil", "list")])
        if t[0] in ("adt", "opt"):
            return self.ctor(t, 0)
        if t[0] == "rec":
            fs = g.p.rec(t[1])
            return Node("record", t, [fn for fn, _ in fs], [self.leaf(ft) for _, ft in fs])
        if t[0] == "tup":
            return Node("tuple", t, (), [self.leaf(x) for x in t[1]])
        if is_fn(t):
            return self.stored_fn(t, 0)
        raise ValueError(t)

    def field_of(self, t):
        """`x.f`, if some record variable has a field of type t."""
        opts = [(n, rt, fn) for n, rt, k in self.env
                if k == "val" and isinstance(rt, tuple) and rt[0] == "rec"
                for fn, ft in self.g.p.rec(rt[1]) if ft == t]
        if not opts:
            return None
        n, rt, fn = self.g.pick(opts)
        return Node("field", t, (fn,), [Node("var", rt, (n,))])

    def array_leaf(self, t):
        g = self.g
        n = t[1]
        r = g.rng.random()
        opts = [v for v, tt, k in self.env if k == "heap" and tt[1] == n]
        if r < 0.15:                    # these make a literal a heap array
            opts += [v for v, tt, k in self.env if k == "arr" and tt == ("arr", n)]
            opts += [v for v, xs in g.p.globals if len(xs) == n]
        if opts and r < 0.6:
            return Node("var", t, (g.pick(opts),))
        rows = [(v, tt) for v, tt in self.mats() if tt[2] == n]
        if rows and 0.6 <= r < 0.7:
            v, tt = g.pick(rows)
            return Node("mrow", t, (v,), [self.index(tt[1], 0)])
        return (self.field_of(t) if r < 0.9 else None) or \
            Node("arrlit", t, (), [self.leaf("int") for _ in range(n)])

    def safe_fns(self, t=None):
        """Function variables that hold lambdas: not our own parameters,
        which may be partial applications of a named function."""
        own = {pn for pn, _ in self.f.params}
        return [(n, tt) for n, tt, k in self.env
                if k == "fn" and n not in own and t in (None, tt)]

    def stored_fn(self, t, d):
        """A function to put into data."""
        opts = self.safe_fns(t)
        if opts and self.g.chance(0.4):
            return Node("var", t, (self.g.pick(opts)[0],))
        return self.lambda_(t, d)

    def ctor(self, t, d):
        g = self.g
        cs = g.p.adt(adt_of(t))
        if d <= 0:
            cs = [c for c in cs if t not in c[1]]
        cn, fts = g.pick(cs)
        return Node("ctor", t, (cn,), [self.expr(ft, d - 1) if d > 0 else self.leaf(ft)
                                       for ft in fts])

    def arrays(self):
        return [(n, t) for n, t, k in self.env
                if k == "heap" or k == "arr" and t[0] == "arr"] + \
               [(n, ("arr", len(v))) for n, v in self.g.p.globals]

    def mats(self):
        return [(n, t) for n, t, k in self.env if k == "arr" and t[0] == "mat"]

    def index(self, n, d):
        """An int expression in [0, n)."""
        g = self.g
        lv = [v for v in self.loopvars() if v in self.ranges
              and 0 <= self.ranges[v][0] and self.ranges[v][1] <= n]
        if lv and g.chance(0.6):
            return Node("var", "int", (g.pick(lv),))
        if g.chance(0.35):
            return Node("int", "int", (g.rng.randint(0, n - 1),))
        e = self.expr("int", d) if d > 0 else self.leaf("int")
        return Node("bin", "int", ("%",), [e, Node("int", "int", (n,))])

    def aread(self, arr, d):
        n, t = arr
        if self.g.chance(0.1):
            return Node("alen", "int", (n,))
        return Node("aget", "int", (n,), [self.index(t[1], d - 1)])

    # ---- strings and chars -------------------------------------------------
    def length_of(self, s):
        return Node("strop", "int", ("String.length",), [Node("var", "string", (s,))])

    def upto(self, e, n):
        """e reduced to 0 .. n - 1, n > 0."""
        return Node("bin", "int", ("%",), [e, n])

    def printf(self, d):
        """(format, arguments)"""
        g = self.g
        fmt, args = "", []
        for _ in range(g.rng.randint(1, 4)):
            r = g.rng.random()
            if r < 0.35:
                fmt += g.text_lit().replace("%", "%%")
            else:
                h, t = g.pick([("%d", "int"), ("%s", "string"), ("%s", "string"),
                               ("%c", "char"), ("%b", "bool")])
                fmt += h
                args.append(self.expr(t, d - 1))
        return fmt, args

    def string_expr(self, d):
        g = self.g
        r = g.rng.random()
        if r < 0.4:
            return Node("bin", "string", ("^",),
                        [self.expr("string", d - 1), self.expr("string", d - 1)])
        if r < 0.5:
            return Node("strop", "string", ("string_of_int",), [self.expr("int", d - 1)])
        if r < 0.54:
            return Node("strop", "string", ("string_of_bool",), [self.expr("bool", d - 1)])
        if r < 0.64:
            fmt, args = self.printf(d)
            return Node("sprintf", "string", (fmt,), args)
        if r < 0.72:
            n = Node("int", "int", (g.rng.randint(0, 4),)) if g.chance(0.5) else \
                self.upto(self.expr("int", d - 1), Node("int", "int", (5,)))
            return Node("strop", "string", ("String.make",), [n, self.expr("char", d - 1)])
        names = self.vars_of("string")
        if r < 0.86 and names:
            s = g.pick(names)
            one = Node("int", "int", (1,))
            cut = g.fresh()
            i = Node("var", "int", (cut,))
            start = self.upto(self.expr("int", d - 1),
                              Node("bin", "int", ("+",), [self.length_of(s), one]))
            rest = Node("bin", "int", ("-",), [self.length_of(s), i])
            args = g.pick([[Node("int", "int", (0,)), i], [i, rest],
                           [i, Node("bin", "int", ("/",), [rest, Node("int", "int", (2,))])]])
            return Node("let", "string", (cut,), [start, Node(
                "strop", "string", ("String.sub",), [Node("var", "string", (s,))] + args)])
        return self.leaf("string")

    def char_expr(self, d):
        g = self.g
        r = g.rng.random()
        names = self.vars_of("string")
        if r < 0.5 and names:
            s = g.pick(names)
            some = Node("bin", "bool", (">",), [self.length_of(s), Node("int", "int", (0,))])
            at = self.upto(self.expr("int", d - 1), self.length_of(s))
            return Node("if", "char", (), [some, Node(
                "sget", "char", (), [Node("var", "string", (s,)), at]), self.leaf("char")])
        if r < 0.6:
            return Node("strop", "char", ("Char.chr",), [Node("bin", "int", ("+",), [
                self.upto(self.expr("int", d - 1), Node("int", "int", (90,))),
                Node("int", "int", (33,))])])
        return self.leaf("char")

    def text_int(self, d):
        g = self.g
        r = g.rng.random()
        if r < 0.45:
            return Node("strop", "int", ("String.length",), [self.expr("string", d - 1)])
        if r < 0.65:
            return Node("strop", "int", ("Char.code",), [self.expr("char", d - 1)])
        if r < 0.85:
            t = g.pick(["string", "string", "char", "int", "bool"])
            return Node("strop", "int", ("compare",),
                        [self.expr(t, d - 1), self.expr(t, d - 1)])
        s = (Node("strop", "string", ("string_of_int",), [self.expr("int", d - 1)])
             if g.chance(0.4) else self.expr("string", d - 1))
        return Node("parse", "int", (g.fresh("m"),), [s, self.expr("int", d - 1)])

    def text_bool(self, d):
        g = self.g
        names = self.vars_of("string")
        if names and g.chance(0.3):      # stops at the end only if lazy
            s, k = g.pick(names), g.rng.randint(0, 3)
            k = Node("int", "int", (k,))
            at = Node("sget", "char", (), [Node("var", "string", (s,)), k])
            test = Node("bin", "bool", ("=",), [at, self.leaf("char")])
            if g.chance(0.5):
                inside = Node("bin", "bool", ("<",), [k, self.length_of(s)])
                return Node("bin", "bool", ("&&",), [inside, test])
            outside = Node("bin", "bool", (">=",), [k, self.length_of(s)])
            return Node("bin", "bool", ("||",), [outside, test])
        t = g.pick(["string", "string", "char", "bool"])
        return Node("bin", "bool", (g.pick(["=", "!=", "<", "<=", ">", ">="]),),
                    [self.expr(t, d - 1), self.expr(t, d - 1)])

    def print_(self, d):
        g = self.g
        r = g.rng.random()
        if r < 0.4:
            fmt, args = self.printf(d)
            return Node("print", "unit", (fmt + g.pick(["\n", "\n", ""]),), args)
        f, t = g.pick([("print_string", "string"), ("print_endline", "string"),
                       ("print_int", "int"), ("print_char", "char"),
                       ("print_newline", None)])
        return Node("print", "unit", (f,), [self.expr(t, d - 1)] if t else [])

    def int_expr(self, d):
        g = self.g
        if g.text and g.chance(0.12):
            return self.text_int(d)
        r = g.rng.random()
        if r < 0.4:
            op = g.pick(["+", "-", "*", "+", "-"])
            return Node("bin", "int", (op,), [self.expr("int", d - 1), self.expr("int", d - 1)])
        if r < 0.5:
            op = g.pick(["/", "%"])
            if g.chance(0.6):
                dv = g.pick([1, 2, 3, 7, -2, -3, 16, 65536, -1])
                div = Node("int", "int", (dv,))
            else:
                div = Node("bin", "int", ("+",), [
                    Node("bin", "int", ("%",), [self.expr("int", d - 1), Node("int", "int", (5,))]),
                    Node("int", "int", (6,))])
            return Node("bin", "int", (op,), [self.expr("int", d - 1), div])
        if r < 0.6:
            arrs = self.arrays()
            if arrs:
                return self.aread(g.pick(arrs), d)
            ms = self.mats()
            if ms:
                n, t = g.pick(ms)
                return Node("mget", "int", (n,), [self.index(t[1], d - 1), self.index(t[2], d - 1)])
        if r < 0.68:
            fns = [(n, t) for n, t, k in self.env if k == "fn"]
            if fns:
                n, t = g.pick(fns)
                return Node("callv", "int", (n,), [self.expr("int", d - 1) for _ in range(t[1])])
        if r < 0.72:
            cs = [(n, t, fn, ft) for n, t, k in self.env
                  if k == "val" and isinstance(t, tuple) and t[0] == "rec"
                  for fn, ft in g.p.rec(t[1]) if is_fn(ft)]
            if cs:
                n, t, fn, ft = g.pick(cs)
                return Node("callf", "int", (fn,), [Node("var", t, (n,))] + [
                    self.expr("int", d - 1) for _ in range(ft[1])])
        if r < 0.75:
            return Node("conv", "int", ("to_int",), [self.expr("float", d - 1)])
        if r < 0.78:
            recs = [(n, t) for n, t, k in self.env if k == "val" and isinstance(t, tuple) and t[0] == "rec"]
            ints = [(n, t, fn) for n, t in recs for fn, ft in g.p.rec(t[1]) if ft == "int"]
            if ints:
                n, t, fn = g.pick(ints)
                return Node("field", "int", (fn,), [Node("var", t, (n,))])
        return self.leaf("int")

    def float_expr(self, d):
        g = self.g
        r = g.rng.random()
        if r < 0.45:
            op = g.pick(["+.", "-.", "*.", "+.", "*."])
            return Node("bin", "float", (op,), [self.expr("float", d - 1), self.expr("float", d - 1)])
        if r < 0.55:
            dv = 0.0
            while dv == 0.0:
                dv = g.float_lit()
            return Node("bin", "float", ("/.",), [self.expr("float", d - 1), Node("float", "float", (dv,))])
        if r < 0.7:
            return Node("conv", "float", ("to_float",), [self.expr("int", d - 1)])
        return self.leaf("float")

    def bool_expr(self, d):
        g = self.g
        if g.text and g.chance(0.3):
            return self.text_bool(d)
        r = g.rng.random()
        if r < 0.08:
            op = g.pick(["<", "<=", ">", ">="])
            return Node("bin", "bool", (op,), [self.expr("float", d - 1), self.expr("float", d - 1)])
        if r < 0.5:
            op = g.pick(["<", "<=", ">", ">=", "=", "!="])
            return Node("bin", "bool", (op,), [self.expr("int", d - 1), self.expr("int", d - 1)])
        if r < 0.75:
            op = g.pick(["&&", "||"])
            return Node("bin", "bool", (op,), [self.expr("bool", d - 1), self.right_side(d - 1)])
        return self.leaf("bool")

    def right_side(self, d):
        """A bool, half the time with something a program can see."""
        g = self.g
        e = self.expr("bool", d)
        if g.chance(0.5):
            return e
        call = self.call("bool", d) if not self.in_lambda and g.chance(0.3) else None
        if call is not None:
            return call
        act = self.assign(1) if self.in_lambda else self.stmt(min(d, 1))
        return e if act is None else Node("seq", "bool", (), [act, e])

    def if_(self, t, d):
        return Node("if", t, (), [self.expr("bool", d - 1), self.expr(t, d - 1), self.expr(t, d - 1)])

    def let_(self, t, d):
        g = self.g
        bt = g.pick(g.data_types() + ["int"] * 3)
        v = g.fresh()
        e1 = self.expr(bt, d - 1)
        sub = self.child()
        sub.env.append(bound(v, bt))
        if not self.in_lambda and g.chance(0.12) and t != "unit":
            # local closure
            ft = ("fn", g.pick([1, 2]))
            lam = self.lambda_(ft, d - 1)
            fv = g.fresh("h")
            sub2 = self.child()
            sub2.env.append((fv, ft, "fn"))
            return Node("letfn", t, (fv,), [lam, sub2.expr(t, d - 1)])
        return Node("let", t, (v,), [e1, sub.expr(t, d - 1)])

    def letheap(self, t, d):
        """`let a = Array.make n x`: a fresh array per evaluation, so also
        in re-entered functions. Kind "heap": not for arr[..] parameters."""
        g = self.g
        v = g.fresh()
        n = g.pick([1, 2, 3, 5, 8, 17])
        size = Node("int", "int", (n,))
        if g.chance(0.4):               # a length only known at run time
            size = Node("bin", "int", ("+",), [
                size, Node("bin", "int", ("%",), [self.expr("int", d - 1),
                                                   Node("int", "int", (1,))])])
        init = self.expr("int", d - 1)
        sub = self.child()
        sub.env.append((v, ("arr", n), "heap"))
        return Node("letheap", t, (v,), [size, init, sub.body(t, d - 1)])

    def letstate(self, t, d):
        g = self.g
        r = g.rng.random()
        sub = self.child()
        v = g.fresh()
        if r < 0.4:
            rt = g.pick(["int", "int", "bool", "list"])
            rt = g.field_type(rt)
            init = self.expr(rt, d - 1)
            sub.env.append((v, ("ref", rt), "ref"))
            return Node("letref", t, (v,), [init, self.aliased(sub, v, ("ref", rt), t, d)])
        if r < 0.8:
            n = g.pick([1, 2, 3, 4, 5, 8])
            els = [self.expr("int", d - 2) for _ in range(n)]
            sub.env.append((v, ("arr", n), "arr"))
            return Node("letarr", t, (v,), els + [self.aliased(sub, v, ("array", n), t, d)])
        rows, cols = g.pick([(2, 2), (2, 3), (3, 2)])
        els = [self.expr("int", d - 2) for _ in range(rows * cols)]
        sub.env.append((v, ("mat", rows, cols), "arr"))
        return Node("letmat", t, (v, rows, cols), els + [sub.body(t, d - 1)])

    def aliased(self, sub, v, vt, t, d):
        """The body of a binding of [v], sometimes with a second name."""
        if not self.g.chance(0.25):
            return sub.body(t, d - 1)
        w = self.g.fresh()
        sub.env.append(bound(w, vt))
        return Node("let", t, (w,), [Node("var", vt, (v,)), sub.body(t, d - 1)])

    def arg_for(self, t, bound, d=1, callee=None):
        g = self.g
        if isinstance(t, tuple) and t[0] in ("arr", "mat"):
            opts = [n for n, tt, k in self.env if k == "arr" and tt == t]
            if t[0] == "arr":
                opts += [n for n, v in g.p.globals if len(v) == t[1]]
            if t[0] == "arr" and (not opts or g.chance(0.15)):
                return Node("arrlit", t, (), [self.expr("int", d - 1) for _ in range(t[1])])
            if not opts:
                return None
            return Node("var", t, (g.pick(opts),))
        if isinstance(t, tuple) and t[0] == "fn":
            return self.fn_value(t, d, callee)
        e = self.expr(t, d)
        if bound is not None:
            e = Node("bin", "int", ("%",), [e, Node("int", "int", (bound,))])
        return e

    def call(self, t, d):
        g = self.g
        if self.in_lambda:
            return None
        fs = g.callable_funcs(t)
        if not fs:
            return None
        return self.call_to(g.pick(fs), d)

    def call_to(self, f, d):
        g = self.g
        t = f.ret
        bounds = g.bounds.get(f.name, [None] * len(f.params))
        args = []
        for (pn, pt), b in zip(f.params, bounds):
            a = self.arg_for(pt, b, d - 1, f.name)
            if a is None:
                return None
            args.append(a)
        return Node("call", t, (f.name,), args)

    def fn_value(self, t, d, callee=None):
        g = self.g
        n = t[1]
        opts = [nm for nm, tt, k in self.env if k == "fn" and tt == t]
        r = g.rng.random()
        if opts and r < 0.35:
            return Node("var", t, (g.pick(opts),))
        if r < 0.6 and not self.in_lambda:
            # partial application of a plain all-int function: one that
            # calls `callee` enters it again through this value
            cands = [f for f in g.p.funcs[:g.fidx]
                     if f.kind == "plain" and f.ret == "int" and len(f.params) >= n
                     and all(pt == "int" for _, pt in f.params)]
            if cands:
                f = g.pick(cands)
                k = len(f.params) - n
                sub = self.child()
                sub.in_lambda = False
                return Node("pa", t, (f.name,), [self.expr("int", max(0, d - 1)) for _ in range(k)])
        return self.lambda_(t, d)

    def lambda_(self, t, d):
        g = self.g
        ps = [g.fresh("y") for _ in range(t[1])]
        sub = self.child()
        sub.in_lambda = True
        sub.selfcall = None
        sub.env = [(n, tt, k) for n, tt, k in self.env
                   if k in ("val", "loop") and tt in ("int", "bool", "string", "char")
                   or k in ("ref", "heap", "arr")
                   or k == "val" and isinstance(tt, tuple) and tt[0] == "rec"]
        sub.env += [(n, tt, "fn") for n, tt in self.safe_fns()]
        sub.env += [(p, "int", "val") for p in ps]
        sub.ranges = {}
        body = sub.expr("int", min(d, 2))
        if g.chance(0.4):
            change = sub.assign(1)
            if change is not None:
                body = Node("seq", "int", (), [change, body])
        if g.chance(0.15):              # a ref of its own
            r = g.fresh()
            sub.env.append((r, ("ref", "int"), "ref"))
            body = Node("letref", "int", (r,), [body, Node("seq", "int", (), [
                Node("assign", "unit", (r,), [sub.expr("int", 1)]),
                Node("deref", "int", (r,))])])
        return Node("lam", t, ps, [body])

    # ---- match ---------------------------------------------------------------
    def match(self, t, d):
        g = self.g
        cands = [(n, tt) for n, tt, k in self.env if k == "val"]
        r = g.rng.random()
        st = None
        if cands and r < 0.6:
            n, st = g.pick(cands)
            scrut = Node("var", st, (n,))
        else:
            st = g.pick(g.data_types())
            scrut = self.expr(st, d - 1)
            if scrut.k == "nil":
                # a bare `[]` scrutinee leaves the element type unresolved
                # (typing quirk: `h` in `h :: t` stays a type variable)
                scrut = Node("cons", "list", (), [self.leaf("int"), scrut])
        pats, bodies = [], []

        def arm(pat, binds):
            sub = self.child()
            for bn, bt in binds:
                sub.env.append(bound(bn, bt))
            pats.append(pat)
            bodies.append(sub.expr(t, d - 1))

        if st == "int":
            lits = sorted(set(g.rng.randint(-3, 6) for _ in range(g.rng.randint(1, 3))))
            for v in lits:
                arm(("i", v), [])
            if g.chance(0.5):
                arm(("w",), [])
            else:
                v = g.fresh("m")
                arm(("v", v), [(v, "int")])
        elif st in ("string", "char"):
            tag = "s" if st == "string" else "ch"
            lits = [g.text_lit() if st == "string" else g.pick(TEXT_CHARS)
                    for _ in range(g.rng.randint(1, 3))]
            for v in dict.fromkeys(lits):
                arm((tag, v), [])
            v = g.fresh("m")
            arm(("v", v), [(v, st)])
        elif st == "bool" or is_ref(st) or is_array(st):
            return None
        elif st == "list":
            h, tl = g.fresh("h"), g.fresh("tl")
            if g.chance(0.5):
                arm(("nil",), [])
                arm(("cons", ("v", h), ("v", tl)), [(h, "int"), (tl, "list")])
            else:
                h2 = g.fresh("h")
                arm(("cons", ("v", h), ("cons", ("v", h2), ("v", tl))),
                    [(h, "int"), (h2, "int"), (tl, "list")])
                arm(("cons", ("v", h), ("nil",)), [(h, "int")])
                arm(("w",), [])
        elif st[0] in ("adt", "opt"):
            cs = list(g.p.adt(adt_of(st)))
            g.rng.shuffle(cs)
            cut = len(cs)
            if len(cs) > 1 and g.chance(0.3):
                cut = g.rng.randint(1, len(cs) - 1)
            for cn, fts in cs[:cut]:
                ps, binds = [], []
                for ft in fts:
                    if g.chance(0.25):
                        ps.append(("w",))
                    elif ft == ("tup", ("int", "int")) and g.chance(0.5):
                        a, b = g.fresh("m"), g.fresh("m")
                        ps.append(("tup", [("v", a), ("v", b)]))
                        binds += [(a, "int"), (b, "int")]
                    else:
                        v = g.fresh("m")
                        ps.append(("v", v))
                        binds.append((v, ft))
                arm(("c", cn, ps), binds)
            if cut < len(cs):
                arm(("w",), [])
        elif st[0] == "rec":
            fs = list(g.p.rec(st[1]))
            g.rng.shuffle(fs)
            keep = fs[:g.rng.randint(1, len(fs))]
            ps, binds = [], []
            for fn, ft in keep:
                v = g.fresh("m")
                ps.append((fn, ("v", v)))
                binds.append((v, ft))
            arm(("rec", ps), binds)
        elif st[0] == "tup":
            comps = st[1]
            if comps[0] == "int" and g.chance(0.4):
                lit_ = g.rng.randint(-1, 3)
                ps, binds = [("i", lit_)], []
                for ct in comps[1:]:
                    v = g.fresh("m")
                    ps.append(("v", v))
                    binds.append((v, ct))
                arm(("tup", ps), binds)
            ps, binds = [], []
            for ct in comps:
                if g.chance(0.2):
                    ps.append(("w",))
                else:
                    v = g.fresh("m")
                    ps.append(("v", v))
                    binds.append((v, ct))
            arm(("tup", ps), binds)
        else:
            return None
        return Node("match", t, pats, [scrut] + bodies)

    # ---- statements ----------------------------------------------------------
    def say(self):
        self.g.say_ctr += 1
        return Node("say", "unit", (f"s{self.g.say_ctr}",))

    def assign(self, d):
        """`r := e` or `x.f <- e`, if there is something to assign."""
        g = self.g
        opts = [(n, t, None) for n, t, k in self.env if k == "ref"]
        opts += [(n, t, (fn, ft)) for n, t, k in self.env
                 if k == "val" and isinstance(t, tuple) and t[0] == "rec"
                 for fn, ft in g.p.rec(t[1]) if fn in g.p.muts]
        if not opts:
            return None
        n, t, field = g.pick(opts)
        if field is None:
            return Node("assign", "unit", (n,), [self.expr(t[1], d - 1)])
        return Node("fset", "unit", (n, field[0]), [self.expr(field[1], d - 1)])

    def stmt(self, d):
        g = self.g
        if self.in_lambda:
            return Node("unit", "unit")
        r = g.rng.random()
        if d <= 0:
            r = r * 0.45
        arrs = self.arrays()
        if g.text and g.chance(0.3):
            return self.print_(d)
        if r < 0.15:
            change = self.assign(d)
            if change is not None:
                return change
        if r < 0.3 and arrs:
            n, t = g.pick(arrs)
            return Node("aset", "unit", (n,), [self.index(t[1], d - 1), self.expr("int", d - 1)])
        if r < 0.35 and self.mats():
            n, t = g.pick(self.mats())
            if g.chance(0.2):
                return Node("mrset", "unit", (n,), [self.index(t[1], d - 1),
                                                    self.expr(("array", t[2]), d - 1)])
            return Node("mset", "unit", (n,), [self.index(t[1], d - 1), self.index(t[2], d - 1),
                                                self.expr("int", d - 1)])
        if r < 0.45:
            return self.say()
        if r < 0.62 and self.loop_depth < 2:
            return self.for_(d)
        if r < 0.72:
            return Node("if", "unit", (), [self.expr("bool", d - 1), self.stmt(d - 1), self.stmt(d - 1)])
        if r < 0.82:
            c = self.call("unit", d)
            if c is not None:
                return c
            c = self.call(g.pick(["int", "bool"]), d)
            if c is not None:
                # discard a value: `let _ = f(..) in ()` is not in the
                # grammar, so bind it to a fresh unused name
                v = g.fresh()
                return Node("let", "unit", (v,), [c, Node("unit", "unit")])
        if r < 0.9:
            return self.letstate("unit", d)
        if r < 0.95:
            m = self.match("unit", d)
            if m is not None:
                return m
        return self.say()

    def for_(self, d):
        g = self.g
        v = g.fresh("i")
        sub = self.child()
        sub.loop_depth += 1
        if g.chance(0.6):
            lo = g.rng.randint(0, 2)
            hi = lo + g.rng.randint(0, 6)
            sub.ranges[v] = (lo, hi)
            lo_n, hi_n = Node("int", "int", (lo,)), Node("int", "int", (hi,))
        else:
            lo_n = Node("bin", "int", ("%",), [self.expr("int", d - 1), Node("int", "int", (4,))])
            hi_n = Node("bin", "int", ("%",), [self.expr("int", d - 1), Node("int", "int", (8,))])
        sub.env.append((v, "int", "loop"))
        body = sub.stmt_block(d - 1, g.rng.randint(1, 3))
        return Node("for", "unit", (v,), [lo_n, hi_n, body])


def generate(seed, size=1.0):
    g = Gen(seed, size)
    return g.program()
