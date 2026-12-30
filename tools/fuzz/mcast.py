"""Fuzzer AST: one tree serves the printer (MCaml source), the reference
evaluator (oracle.py) and the shrinker (shrink.py).

Types are plain values:
  'int' 'bool' 'float' 'unit' 'list'         (list = int list; float = Q16.16)
  'string' 'char'                            (Python strings, a char of length 1)
  ('arr', n)   ('mat', r, c)                 (int elements; arr[..], mat[..])
  ('array', n)                               (`int array` of length n)
  ('ref', t)
  ('adt', name)                              (monomorphic, declared per program)
  ('opt',)                                   (`int op`, the polymorphic decl at int)
  ('rec', name)  ('tup', (t1, t2, ...))      (int/bool/fn components)
  ('fn', n)                                  (n int args -> int)

A Node is (kind, type, attrs, children): attrs are non-node data (names,
literals, patterns), children the sub-expressions. Kinds and layouts are
listed in print_expr below.
"""
import re
import zlib


class Node:
    __slots__ = ("k", "t", "a", "c")

    def __init__(self, k, t, a=(), c=()):
        self.k = k
        self.t = t
        self.a = tuple(a)
        self.c = list(c)

    def copy(self):
        return Node(self.k, self.t, self.a, [ch.copy() for ch in self.c])

    def walk(self):
        yield self
        for ch in self.c:
            yield from ch.walk()


class Func:
    def __init__(self, name, params, ret, body, kind="plain"):
        self.name = name
        self.params = params        # [(name, type)]
        self.ret = ret
        self.body = body
        self.kind = kind            # plain | entry | rec | loop | mutual | walk

    def copy(self):
        return Func(self.name, list(self.params), self.ret, self.body.copy(),
                    self.kind)


class Program:
    def __init__(self):
        self.adts = []      # (name, [(ctor, [field types])])
        self.recs = []      # (name, [(field, type)])
        self.muts = set()   # names of the mutable fields
        self.use_opt = False
        self.globals = []   # (name, [ints])
        self.funcs = []     # [Func], definition order
        self.entries = []   # names of entry functions (all `(int,int,int) -> int`)

    def copy(self):
        p = Program()
        p.adts = [(n, [(c, list(ts)) for c, ts in cs]) for n, cs in self.adts]
        p.recs = [(n, list(fs)) for n, fs in self.recs]
        p.muts = set(self.muts)
        p.use_opt = self.use_opt
        p.globals = [(n, list(v)) for n, v in self.globals]
        p.funcs = [f.copy() for f in self.funcs]
        p.entries = list(self.entries)
        return p

    def func(self, name):
        for f in self.funcs:
            if f.name == name:
                return f
        return None

    def adt(self, name):
        for n, cs in self.adts:
            if n == name:
                return cs
        if name == "op":
            return OPT_CTORS
        raise KeyError(name)

    def rec(self, name):
        for n, fs in self.recs:
            if n == name:
                return fs
        raise KeyError(name)


OPT_CTORS = [("No", []), ("So", ["int"])]


def type_str(t):
    if isinstance(t, str):
        return t
    tag = t[0]
    if tag == "arr":
        return f"arr[int, {t[1]}]"
    if tag == "mat":
        return f"mat[int, {t[1]}, {t[2]}]"
    if tag == "array":
        return "int array"
    if tag == "ref":
        return f"int list ref" if t[1] == "list" else f"{type_str(t[1])} ref"
    if tag == "adt":
        return t[1]
    if tag == "rec":   # name, type of the first field
        return t[1] if t[2] == "int" else f"({type_str(t[2])}) {t[1]}"
    if tag == "opt":
        return "int op"
    if tag == "tup":
        return "(" + " * ".join(comp_str(x) for x in t[1]) + ")"
    if tag == "fn":
        return " -> ".join(["int"] * t[1] + ["int"])
    raise ValueError(t)


def comp_str(t):
    """A type as one component of a tuple or constructor."""
    s = type_str(t)
    return f"({s})" if isinstance(t, tuple) and t[0] == "fn" else s


def adt_of(t):
    """Constructor-bearing type name for match/ctor: ('adt',n) or ('opt',)."""
    return "op" if t[0] == "opt" else t[1]


# --- printing --------------------------------------------------------------

NEGATED = {"<": ">=", ">=": "<", ">": "<=", "<=": ">"}


def strlit(s, quote='"'):
    out = []
    for ch in s:
        if ch in (quote, "\\"):
            out.append("\\" + ch)
        elif ch == "\n":
            out.append("\\n")
        else:
            out.append(ch)
    return quote + "".join(out) + quote


def lit(n):
    return f"({n})" if n < 0 else str(n)


def as_arg(s):
    """[s] as an argument of `f x y`, in parentheses unless it has them."""
    if re.fullmatch(r"[\w.]+(\[[^\[\]]*\])?", s) or s == "[]":
        return s
    if re.fullmatch(r'"([^"\\]|\\.)*"|\'([^\'\\]|\\.)\'', s):
        return s
    if s[0] not in "([{":
        return f"({s})"
    # brackets inside literals do not count
    text = re.sub(r'"([^"\\]|\\.)*"|\'([^\'\\]|\\.)\'', lambda m: "x" * len(m.group()), s)
    depth = 0
    for i, c in enumerate(text):
        depth += (c in "([{") - (c in ")]}")
        if depth == 0:
            return s if i == len(s) - 1 else f"({s})"
    return f"({s})"


def print_fields(xs, show):
    """A constructor's argument: `C x`, `C (x, y)`."""
    if len(xs) == 1:
        return as_arg(show(xs[0]))
    return "(" + ", ".join(show(x) for x in xs) + ")"


def spelling(text, n):
    """Which of [n] equivalent spellings to print: fixed by the text, so
    a program always prints the same way. 0 is the plain one."""
    return zlib.crc32(text.encode()) % n


def print_call(f, xs):
    args = [as_arg(print_expr(x)) for x in xs]
    if args and spelling(f + "".join(args), 5) == 1:
        return "(" + " ".join([f] + args[:-1]) + " @@ " + args[-1] + ")"
    return f + " " + (" ".join(args) or "()")


def print_bin(op, l, r):
    alt = spelling(l + op + r, 4)
    if op == "%" and alt % 2:
        op = "mod"
    elif op == "!=" and alt % 2:
        op = "<>"
    elif op in NEGATED and alt == 1:
        return f"(not ({l} {NEGATED[op]} {r}))"
    if spelling(r + op + l, 8) == 1:
        return f"(( {op} ) {as_arg(l)} {as_arg(r)})"
    return f"({l} {op} {r})"


def print_let(x, e, body):
    """`let x = e in body`, plain, with a type, or with `and`."""
    rhs = print_expr(e)
    alt = spelling(x + rhs, 4)
    typ = ""
    if e.t in ("int", "bool", "float", "string", "char"):
        if alt == 1:
            typ = f" : {e.t}"
        elif alt == 2:
            rhs = f"({rhs} : {e.t})"
    if (alt == 3 and body.k == "let" and body.a[0] != x
            and not re.search(rf"\b{x}\b", print_expr(body.c[0]))):
        return (f"(let {x} = {rhs} and {body.a[0]} = {print_expr(body.c[0])}"
                f" in {print_expr(body.c[1])})")
    return f"(let {x}{typ} = {rhs} in {print_expr(body)})"


def print_pat(p):
    tag = p[0]
    if tag == "w":
        return "_"
    if tag == "v":
        return p[1]
    if tag == "i":
        return str(p[1])            # MINUS INT is a pattern atom
    if tag == "s":
        return strlit(p[1])
    if tag == "ch":
        return strlit(p[1], "'")
    if tag == "c":
        if not p[2]:
            return p[1]
        return f"{p[1]} " + print_fields(p[2], print_pat)
    if tag == "tup":
        return "(" + ", ".join(print_pat(x) for x in p[1]) + ")"
    if tag == "rec":
        return "{ " + "; ".join(f"{f} = {print_pat(x)}" for f, x in p[1]) + " }"
    if tag == "nil":
        return "[]"
    if tag == "cons":
        elems, rest = [p[1]], p[2]
        while rest[0] == "cons":
            elems, rest = elems + [rest[1]], rest[2]
        if rest[0] == "nil":
            return "[" + "; ".join(print_pat(x) for x in elems) + "]"
        return f"({print_pat(p[1])} :: {print_pat(p[2])})"
    if tag == "b":
        return "true" if p[1] else "false"
    raise ValueError(p)


def print_expr(n):
    k, a, c = n.k, n.a, n.c
    P = print_expr
    if k == "int":
        return lit(a[0])
    if k == "bool":
        return "true" if a[0] else "false"
    if k == "float":                     # a = (value as a Python float,)
        txt = repr(abs(a[0]))
        return f"(-{txt})" if a[0] < 0 else txt
    if k == "conv":                      # a = ("to_int"|"to_float",), c = [e]
        return print_call(a[0], c)
    if k == "str":
        return strlit(a[0])
    if k == "chr":
        return strlit(a[0], "'")
    if k == "strop":                     # a = (function,), c = args
        return print_call(a[0], c)
    if k == "sget":                      # c = [string, position]
        return f"{as_arg(P(c[0]))}.[{P(c[1])}]"
    if k == "parse":                     # a = (variable,), c = [string, if none]
        return (f"(match {print_call('int_of_string_opt', c[:1])} with "
                f"Some {a[0]} -> {a[0]} | None -> {P(c[1])})")
    if k == "print":                     # a = (function or format,), c = args
        if a[0].startswith("print_"):
            return "(" + (print_call(a[0], c) if c else a[0] + " ()") + ")"
        f = "Printf.printf " + strlit(a[0])
        return "(" + " ".join([f] + [as_arg(P(x)) for x in c]) + ")"
    if k == "sprintf":
        f = "Printf.sprintf " + strlit(a[0])
        return "(" + " ".join([f] + [as_arg(P(x)) for x in c]) + ")"
    if k == "unit":
        return "()"
    if k == "var":
        return a[0]
    if k == "bin":                       # a = (op,), c = [l, r]
        return print_bin(a[0], P(c[0]), P(c[1]))
    if k == "if":
        return f"(if {P(c[0])} then {P(c[1])} else {P(c[2])})"
    if k == "let":                       # a = (name,), c = [e1, e2]
        return print_let(a[0], c[0], c[1])
    if k == "letref":                    # a = (name,), c = [init, body]
        return f"(let {a[0]} = ref {as_arg(P(c[0]))} in {P(c[1])})"
    if k == "letarr":                    # a = (name,), c = elems + [body]
        els = "; ".join(P(x) for x in c[:-1])
        return f"(let {a[0]} = [| {els} |] in {P(c[-1])})"
    if k == "letmat":                    # a = (name, rows, cols), c = elems + [body]
        r, cl = a[1], a[2]
        rows = []
        for i in range(r):
            rows.append("[| " + "; ".join(P(x) for x in c[i * cl:(i + 1) * cl]) + " |]")
        return f"(let {a[0]} = [| {'; '.join(rows)} |] in {P(c[-1])})"
    if k == "letfn":                     # a = (name,), c = [lam, body]
        return f"(let {a[0]} = {P(c[0])} in {P(c[1])})"
    if k == "seq":
        return "(" + "; ".join(P(x) for x in c) + ")"
    if k == "say":
        return f'cmd! "say {a[0]}"'
    if k == "call":                      # a = (fname,), c = args
        return print_call(a[0], c)
    if k == "deref":
        return f"(!{a[0]})"
    if k == "newref":                    # c = [init]
        return f"(ref {as_arg(P(c[0]))})"
    if k == "arrlit":                    # c = elems
        return "[| " + "; ".join(P(x) for x in c) + " |]"
    if k == "mrow":                      # a = (matrix,), c = [idx]
        return f"{a[0]}.({P(c[0])})"
    if k == "mrset":                     # a = (matrix,), c = [idx, row]
        return f"({a[0]}.({P(c[0])}) <- {P(c[1])})"
    if k == "fset":                      # a = (var, field), c = [e]
        return f"({a[0]}.{a[1]} <- {P(c[0])})"
    if k == "assign":                    # a = (refname,), c = [e]
        return f"({a[0]} := {P(c[0])})"
    if k == "letheap":                   # a = (name,), c = [length, init, body]
        make = print_call("Array.make", c[:2])
        return f"(let {a[0]} = {make} in {P(c[2])})"
    if k == "alen":
        return f"(Array.length {a[0]})"
    if k == "aget":                      # a = (arr,), c = [idx]
        return f"{a[0]}.({P(c[0])})"
    if k == "aset":                      # a = (arr,), c = [idx, v]
        return f"({a[0]}.({P(c[0])}) <- {P(c[1])})"
    if k == "mget":
        return f"{a[0]}.({P(c[0])}).({P(c[1])})"
    if k == "mset":
        return f"({a[0]}.({P(c[0])}).({P(c[1])}) <- {P(c[2])})"
    if k == "for":                       # a = (var,), c = [lo, hi, body]
        return f"(for {a[0]} = {P(c[0])} to {P(c[1])} do {P(c[2])} done)"
    if k == "ctor":                      # a = (C,), c = fields
        if not c:
            return a[0]
        return f"{a[0]} " + print_fields(c, P)
    if k == "match":                     # a = pats, c = [scrut] + bodies
        arms = " ".join(f"| {print_pat(p)} -> {P(b)}" for p, b in zip(a, c[1:]))
        return f"(match {P(c[0])} with {arms})"
    if k == "tuple":
        return "(" + ", ".join(P(x) for x in c) + ")"
    if k == "record":                    # a = fields (source order), c = values
        return "{ " + "; ".join(f"{f} = {P(x)}" for f, x in zip(a, c)) + " }"
    if k == "field":                     # a = (field,), c = [e]
        return f"({P(c[0])}).{a[0]}"
    if k == "callf":                     # a = (field,), c = [record] + args
        return print_call(f"({P(c[0])}).{a[0]}", c[1:])
    if k == "nil":
        return "[]"
    if k == "cons":
        return f"({P(c[0])} :: {P(c[1])})"
    if k == "lam":                       # a = params, c = [body]
        ps = " ".join(f"({p} : int)" for p in a) or "()"
        return f"(fun {ps} -> {P(c[0])})"
    if k == "callv":                     # a = (var,), c = args
        return print_call(a[0], c)
    if k == "pa":                        # partial application, a = (fname,), c = supplied
        return print_call(a[0], c) if c else a[0]
    raise ValueError(k)


def print_program(p):
    out = []
    for name, ctors in p.adts:
        cs = []
        for cn, fts in ctors:
            if fts:
                cs.append(f"{cn} of " + " * ".join(comp_str(t) for t in fts))
            else:
                cs.append(cn)
        out.append(f"type {name} = " + " | ".join(cs))
    if p.use_opt:
        out.append("type 'a op = No | So of 'a")
    # A record whose first field is not an int has that type as a parameter.
    for name, fields in p.recs:
        generic = fields[0][1] != "int"
        ts = ["'a" if generic and i == 0 else type_str(t)
              for i, (_, t) in enumerate(fields)]
        out.append(f"type {chr(39) + 'a ' if generic else ''}{name} = {{ " +
                   "; ".join(f"{'mutable ' if f in p.muts else ''}{f} : {t}"
                             for (f, _), t in zip(fields, ts)) + " }")
    for name, vals in p.globals:
        out.append(f"let {name} = [| " + "; ".join(lit(v) for v in vals) + " |]")
    for f in p.funcs:
        # Half the helpers leave their int parameters for inference to find.
        open_int = f.kind != "entry" and int(re.sub(r"\D", "", f.name) or 0) % 2
        ps = " ".join(f"({n} : {chr(39) + n if open_int and t == 'int' else type_str(t)})"
                      for n, t in f.params) or "()"
        body = print_expr(f.body)
        if spelling(f.name + body, 4) == 1:
            args = [f"({type_str(t)})" for _, t in f.params] or ["unit"]
            typ = " -> ".join(args + [f"({type_str(f.ret)})"])
            names = " ".join(n for n, _ in f.params) or "()"
            out.append(f"let rec {f.name} : {typ} = fun {names} ->\n  {body}")
        else:
            out.append(f"let rec {f.name} {ps} : {type_str(f.ret)} =\n  {body}")
    return "\n".join(out) + "\n"
