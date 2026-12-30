"""Greedy AST shrinker for fuzzer findings.

shrink(prog, seed, res) repeatedly tries smaller well-typed variants of the
program (drop entries/functions/declarations, replace a subtree with a
leaf of its type or with a same-typed child, drop sequence elements,
shrink literals) and keeps a variant whenever it still reproduces the same
finding: same kind, and the configuration that was wrong first is still
wrong while the default build still agrees with the oracle (or, for an
all-builds oracle mismatch, the default build is still wrong). Candidates
that do not compile or that the oracle rejects are simply skipped.
"""
import re
import time

import fuzz
import mcast
from mcast import Node


def _norm_err(s):
    s = re.sub(r"<stdin>:\d+:\d+:", "", s)
    s = re.sub(r"\b[a-z]+\d+", "X", s)
    s = re.sub(r"\d+", "N", s)
    return s.strip().splitlines()[0] if s.strip() else ""


def make_predicate(res, seed):
    kind = res.kind
    if kind in ("compile-crash",):
        key = _norm_err(res.detail)

        def pred(p):
            r = fuzz.check(p, seed, configs=["default"], use_oracle=False)
            return r.kind == kind and _norm_err(r.detail) == key, r
        return pred
    target = "default" if "default" in res.configs else res.configs[0]
    if kind == "compile-fail-config":
        key = _norm_err(res.detail.split("] ", 1)[-1])

        def pred(p):
            r = fuzz.check(p, seed, configs=["default", target], use_oracle=False)
            return (r.kind == kind and target in r.configs
                    and _norm_err(r.detail.split("] ", 1)[-1]) == key), r
        return pred
    if kind in ("debuginfo-not-identical",):
        def pred(p):
            r = fuzz.check(p, seed, configs=["default", "debug"], use_oracle=False)
            return r.kind == kind, r
        return pred
    entry, args = res.where if res.where else (None, None)
    default_wrong = "default" in res.configs
    confs = ["default"] if target == "default" else ["default", target]
    # keep the reference point: if O0 was right, it must stay right
    if default_wrong and "O0" in fuzz.CONFIGS and "O0" not in res.configs:
        confs.append("O0")

    def pred(p):
        if entry is None or p.func(entry) is None:
            return False, None
        r = fuzz.check(p, seed, configs=confs, entries=[entry], inputs=[args])
        if r.status != "finding" or r.kind not in ("oracle-mismatch", "config-divergence", "sim-crash"):
            return False, r
        if target not in r.configs:
            return False, r
        if not default_wrong and "default" in r.configs:
            return False, r
        if default_wrong and "O0" in confs and "O0" in r.configs:
            return False, r
        return True, r
    return pred


# --- candidate generation ----------------------------------------------------

def leaf_for(t, prog):
    if t == "int":
        return Node("int", "int", (0,))
    if t == "bool":
        return Node("bool", "bool", (False,))
    if t == "unit":
        return Node("unit", "unit")
    if t == "string":
        return Node("str", "string", ("",))
    if t == "char":
        return Node("chr", "char", ("a",))
    if t == "list":
        return Node("nil", "list")
    if isinstance(t, tuple):
        if t[0] in ("adt", "opt"):
            try:
                cs = prog.adt(mcast.adt_of(t))
            except KeyError:
                return None
            for cn, fts in sorted(cs, key=lambda c: len(c[1])):
                if t not in fts:
                    return Node("ctor", t, (cn,), [leaf_for(ft, prog) for ft in fts])
        if t[0] == "rec":
            try:
                fs = prog.rec(t[1])
            except KeyError:
                return None
            return Node("record", t, [f for f, _ in fs], [leaf_for(ft, prog) for _, ft in fs])
        if t[0] == "tup":
            return Node("tuple", t, (), [leaf_for(x, prog) for x in t[1]])
        if t[0] == "ref":
            lf = leaf_for(t[1], prog)
            return lf and Node("newref", t, (), [lf])
        if t[0] in ("arr", "array"):
            return Node("arrlit", t, (), [Node("int", "int", (0,)) for _ in range(t[1])])
        if t[0] == "fn":
            return Node("lam", t, [f"z{i}" for i in range(t[1])], [Node("int", "int", (0,))])
    return None


def node_candidates(n, prog):
    """Replacements for node n (smaller first)."""
    out = []
    lf = leaf_for(n.t, prog)
    if lf is not None and not (lf.k == n.k and lf.a == n.a and not n.c):
        out.append(lf)
    if n.k == "int" and n.a[0] not in (0, 1):
        out.append(Node("int", "int", (1,)))
        if abs(n.a[0]) > 2:
            out.append(Node("int", "int", (n.a[0] // 2,)))
    if n.k == "str" and len(n.a[0]) > 1:
        half = len(n.a[0]) // 2
        out += [Node("str", "string", (s,)) for s in (n.a[0][:half], n.a[0][half:])]
    for ch in n.c:
        if ch.t == n.t:
            out.append(ch)
    if n.k == "seq" and len(n.c) > 1:
        for i in range(len(n.c) - 1):
            cs = n.c[:i] + n.c[i + 1:]
            out.append(cs[0] if len(cs) == 1 else Node("seq", n.t, (), cs))
    if n.k == "match" and len(n.c) > 2:
        # an arm body that binds nothing can replace the whole match
        for p, b in zip(n.a, n.c[1:]):
            if not any(pp[0] == "v" for pp in _pat_leaves(p)):
                out.append(b)
    if n.k == "if":
        out.append(n.c[1])
        out.append(n.c[2])
    return out


def _pat_leaves(p):
    tag = p[0]
    if tag in ("w", "v", "i", "nil", "b", "s", "ch"):
        yield p
    elif tag == "c":
        for x in p[2]:
            yield from _pat_leaves(x)
    elif tag == "tup":
        for x in p[1]:
            yield from _pat_leaves(x)
    elif tag == "rec":
        for _, x in p[1]:
            yield from _pat_leaves(x)
    elif tag == "cons":
        yield from _pat_leaves(p[1])
        yield from _pat_leaves(p[2])


def _paths(n, path=()):
    yield path, n
    for i, ch in enumerate(n.c):
        yield from _paths(ch, path + (i,))


def _replace(root, path, new):
    if not path:
        return new
    root = root.copy()
    cur = root
    for i in path[:-1]:
        cur = cur.c[i]
    cur.c[path[-1]] = new.copy()
    return root


def referenced(prog, entries):
    """Function / global names reachable from entries."""
    names = {f.name for f in prog.funcs}
    seen, todo = set(), list(entries)
    while todo:
        fn = todo.pop()
        if fn in seen:
            continue
        seen.add(fn)
        f = prog.func(fn)
        if f is None:
            continue
        for n in f.body.walk():
            for x in n.a:
                if isinstance(x, str) and x in names and x not in seen:
                    todo.append(x)
    return seen


def prune(prog, keep_entries, all_roots=False):
    p = prog.copy()
    p.entries = [e for e in p.entries if e in keep_entries]
    live = referenced(p, p.entries + ([f.name for f in p.funcs] if all_roots else []))
    p.funcs = [f for f in p.funcs if f.name in live]
    return p


def program_candidates(prog):
    # drop functions (compile failures keep unreachable ones alive)
    for f in prog.funcs:
        p = prog.copy()
        p.funcs = [g for g in p.funcs if g.name != f.name]
        p.entries = [e for e in p.entries if e != f.name]
        if p.entries:
            yield p
    # drop entries
    if len(prog.entries) > 1:
        for e in prog.entries:
            p = prog.copy()
            p.entries.remove(e)
            yield p
    # drop declarations
    for i in range(len(prog.globals)):
        p = prog.copy()
        del p.globals[i]
        yield p
    for i in range(len(prog.adts)):
        p = prog.copy()
        del p.adts[i]
        yield p
    for i in range(len(prog.recs)):
        p = prog.copy()
        del p.recs[i]
        yield p
    if prog.use_opt:
        p = prog.copy()
        p.use_opt = False
        yield p
    # shrink global initializers
    for gi, (gname, vals) in enumerate(prog.globals):
        if any(v != 0 for v in vals):
            p = prog.copy()
            p.globals[gi] = (gname, [0] * len(vals))
            yield p
    # replace whole function bodies, then subtrees (top-down)
    for fi, f in enumerate(prog.funcs):
        paths = list(_paths(f.body))
        for path, n in paths:
            for cand in node_candidates(n, prog):
                p = prog.copy()
                p.funcs[fi].body = _replace(p.funcs[fi].body, path, cand)
                yield p
    # drop a function parameter that the body no longer uses
    for fi, f in enumerate(prog.funcs):
        if f.kind == "entry":
            continue
        for pi, (pn, _) in enumerate(f.params):
            if any(pn in n.a for n in f.body.walk()):
                continue
            p = prog.copy()
            del p.funcs[fi].params[pi]
            for g in p.funcs:
                for n in g.body.walk():
                    if n.k == "call" and n.a[0] == f.name and len(n.c) > pi:
                        del n.c[pi]
            yield p


def size(prog):
    return len(mcast.print_program(prog))


def shrink(prog, seed, res, time_budget=300):
    pred = make_predicate(res, seed)
    t0 = time.time()
    entries = [res.where[0]] if res.where else prog.entries
    # a compile failure can sit in a function no entry reaches
    roots = res.kind.startswith("compile") or res.kind.endswith("identical")
    cur = prune(prog, entries, roots)
    ok, r = pred(cur)
    if not ok:
        cur = prog
        ok, r = pred(cur)
        if not ok:
            return None, None
    best_res = r
    improved = True
    while improved and time.time() - t0 < time_budget:
        improved = False
        cur_size = size(cur)
        for cand in program_candidates(cur):
            if time.time() - t0 > time_budget:
                break
            cand = prune(cand, cand.entries, roots)
            if size(cand) >= cur_size:
                continue
            ok, r = pred(cand)
            if ok:
                cur, best_res = cand, r
                improved = True
                break
    return cur, best_res
