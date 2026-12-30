#!/usr/bin/env python3
"""MCAML_NESTED_FILES layout helpers (the inverse of src/layout.ml).

A nested build puts per-function helpers in folders: `fib/call1`,
`fib/arm0`, `main/for3/body/cont2`, shared runtime helpers in `rt/…`.
The flat name is the path with `rt/` dropped and each later `/` turned
back into the separator the compiler used: `_` before `call<N>`, `__`
before everything else (`body`, `arm<N>`, `cont<N>`, a lifted function's
`for<N>` / `lam<N>` / monomorphized aid suffix).

    unnest("main/for3__arr1_arr2/call1") == "main__for3__arr1_arr2_call1"

`files(outdir)` maps flat name -> relative path (no extension) for every
.mcfunction under outdir, so a tool can look files up by flat name in
either layout. A flat build maps every name to itself.

As a script, normalizes a nested build back to the flat layout:

    python3 sim/layout.py SRC_DIR DST_DIR

writes every .mcfunction under SRC_DIR to DST_DIR/<flat>.mcfunction with
each `function mcaml:<path>` reference unnested (other files, e.g.
debuginfo.json, are copied as-is). Exits 1 on a flat-name clash or a
reference to a file that does not exist.
"""
import os
import re
import sys

RT = "rt"
_CALL = re.compile(r"call\d+")
_REF = re.compile(r"(function mcaml:)([a-z0-9_./-]+)")


def unnest(path: str) -> str:
    parts = path.split("/")
    if len(parts) > 1 and parts[0] == RT:
        parts = parts[1:]
    out = parts[0]
    for c in parts[1:]:
        out += ("_" if _CALL.fullmatch(c) else "__") + c
    return out


def files(outdir: str) -> dict:
    """flat name -> relative path without extension, sorted by flat name."""
    found = {}
    for root, dirs, names in os.walk(outdir):
        dirs.sort()
        for n in names:
            if n.endswith(".mcfunction"):
                rel = os.path.relpath(os.path.join(root, n), outdir)
                rel = rel[: -len(".mcfunction")].replace(os.sep, "/")
                flat = unnest(rel)
                if flat in found:
                    raise ValueError(f"{rel} and {found[flat]} both unnest "
                                     f"to {flat}")
                found[flat] = rel
    return dict(sorted(found.items()))


_RECORD = re.compile(r'(\{k:")([a-z0-9_./-]+)(")')


def unnest_refs(text: str) -> str:
    """Unnest `function mcaml:<path>` references and MCAML_YIELD_UNWIND
    resume records (`{k:"<path>"}`, dispatched through a macro)."""
    text = _REF.sub(lambda m: m.group(1) + unnest(m.group(2)), text)
    return _RECORD.sub(lambda m: m.group(1) + unnest(m.group(2)) + m.group(3),
                       text)


def normalize(src: str, dst: str) -> list:
    """Write the flat equivalent of nested build `src` into `dst`.
    Returns the list of dangling references (target file missing)."""
    os.makedirs(dst, exist_ok=True)
    index = files(src)
    rels = set(index.values())
    dangling = []
    for flat, rel in index.items():
        with open(os.path.join(src, rel + ".mcfunction")) as f:
            text = f.read()
        for m in _REF.finditer(text):
            if text.startswith("$(", m.end()):
                # A name completed at run time (apply_dispatch_$(code)):
                # some file must start with it.
                if any(r.startswith(m.group(2)) for r in rels):
                    continue
            if m.group(2) not in rels:
                dangling.append(f"{rel}: {m.group(0)}")
        with open(os.path.join(dst, flat + ".mcfunction"), "w") as f:
            f.write(unnest_refs(text))
    for n in os.listdir(src):
        p = os.path.join(src, n)
        if os.path.isfile(p) and not n.endswith(".mcfunction"):
            with open(p, "rb") as f, open(os.path.join(dst, n), "wb") as g:
                g.write(f.read())
    return dangling


if __name__ == "__main__":
    if len(sys.argv) != 3:
        sys.exit(__doc__)
    try:
        bad = normalize(sys.argv[1], sys.argv[2])
    except ValueError as e:
        sys.exit(f"clash: {e}")
    for b in bad:
        print(f"dangling: {b}")
    sys.exit(1 if bad else 0)
