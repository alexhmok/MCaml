#!/usr/bin/env python3
"""Convert MCaml sources from the old `fun f(x: int) = g(x, 1)` syntax to
OCaml's: `let f (x : int) = g x 1`.

    python3 tools/to_ocaml_syntax.py FILE...          rewrite in place
    python3 tools/to_ocaml_syntax.py --print FILE     print the result

Only the tokens that change are edited, so comments, layout and line
numbers stay. .py and .ml files are converted inside their string
literals, .md files inside ```ocaml fences. Run it once per file: old
`f (a, b)` was two arguments and becomes `f a b`, but in the new syntax
it is one tuple. Array indexing is left as it is: `a[i]` is now written
`a.(i)`, and `a[i] := v` is `a.(i) <- v`.

What changes:
    fun f(x: int, y) = e        let f (x : int) y = e     (rec if used)
    val v = e                   let v = e
    f(a, b + 1), r.f(a)         f a (b + 1), r.f a
    x |> f(a)                   f x a                     (x one operand)
    Some(n), Node(l, r)         Some n, Node (l, r)
    f() naming a function       f
    (int, int) -> int, ref int  int -> int -> int, int ref
    !a[0], !r.x                 !(a[0]), !(r.x)
"""
import os
import re
import sys

KEYWORDS = set("""let in if then else fun val cmd pub true false ref for to do
done region type match with of and rec when as function while downto begin end
lnot land lor lxor lsl lsr asr int float bool unit sel pos arr mat list
darr""".split())

COORD = r"\s*(?:[~^]\s*)?(?:-?\s*\d+(?:\.\d*)?)?\s*"
TOKEN = re.compile(r"""
    (?P<ws>\s+)
  | (?P<com>\(\*)
  | (?P<str>"(?:\\.|[^"\\])*")
  | (?P<coord><(?=\s*[~^\d-])%s,%s,%s>)
  | (?P<sel>@[aeprsn](?![A-Za-z0-9_])(?:\[[^\]]*\])?)
  | (?P<num>\d+(?:\.\d*)?)
  | (?P<tyvar>'[A-Za-z_]\w*)
  | (?P<id>[A-Za-z_][A-Za-z0-9_']*)
  | (?P<op>cmd!|\[\||\|\]|\|>|\|\||->|:=|::|<=|>=|!=|<>|&&|~-\.|\+\.|-\.|\*\.|/\.|.)
""" % (COORD, COORD, COORD), re.X | re.S)

OPEN = {"(": ")", "[": "]", "[|": "|]", "{": "}", "begin": "end"}


class Tok:
    def __init__(self, kind, text, start, end):
        self.kind, self.text, self.start, self.end = kind, text, start, end
        self.pre = ""       # inserted before
        self.post = ""      # inserted after
        self.new = None     # replacement text
        self.match = None   # index of the matching bracket


def tokenize(src):
    toks, i = [], 0
    while i < len(src):
        m = TOKEN.match(src, i)
        kind = m.lastgroup
        if kind == "com":
            depth, j = 1, i + 2
            while depth and j < len(src):
                # MCaml's comments do not nest.
                if src.startswith("*)", j):
                    depth, j = 0, j + 2
                else:
                    j += 1
            i = j
            continue
        i = m.end()
        if kind == "ws":
            continue
        text = m.group()
        if kind == "id" and (text in KEYWORDS):
            kind = "op"
            if text in ("true", "false"):
                kind = "num"
        toks.append(Tok(kind, text, m.start(), m.end()))
    stack = []
    for k, t in enumerate(toks):
        if t.kind == "op" and t.text in OPEN:
            stack.append(k)
        elif t.kind == "op" and t.text in OPEN.values():
            if not stack or OPEN[toks[stack[-1]].text] != t.text:
                raise ValueError(f"unbalanced {t.text!r} at {t.start}")
            j = stack.pop()
            toks[j].match, t.match = k, j
    if stack:
        raise ValueError("unclosed bracket")
    return toks


def arities(src):
    """Number of parameters of every function defined in [src]."""
    out = {}
    try:
        toks = tokenize(src)
    except ValueError:
        return out
    for k, t in enumerate(toks[:-2]):
        if t.text in ("fun", "let", "rec", "and") and toks[k + 1].kind == "id" \
                and toks[k + 2].text == "(":
            out[toks[k + 1].text] = len(split(toks, k + 2))
    return out


def split(toks, o):
    """Token ranges [(first, last)] between the brackets opened at [o]."""
    c = toks[o].match
    if c == o + 1:
        return []
    parts, first, k = [], o + 1, o + 1
    while k < c:
        if toks[k].match is not None and toks[k].match > k:
            k = toks[k].match + 1
            continue
        if toks[k].text == ",":
            parts.append((first, k - 1))
            first = k + 1
        k += 1
    parts.append((first, c - 1))
    return parts


class Converter:
    def __init__(self, src, known=None):
        self.src = src
        self.toks = tokenize(src)
        self.known = dict(known or {})
        self.known.update(arities(src))
        self.done = set()
        self.warnings = []

    def text(self, k):
        return self.toks[k].text if 0 <= k < len(self.toks) else ""

    def wrap(self, a, b):
        self.toks[a].pre = "(" + self.toks[a].pre
        self.toks[b].post += ")"

    def drop(self, k):
        self.toks[k].new = ""

    # -- expressions -------------------------------------------------
    def chain_end(self, k):
        """Last token of the operand at [k], calls included, and whether
        it stays one argument when written in the new syntax."""
        T, n = self.toks, len(self.toks)
        t = T[k]
        simple = True
        if t.text in ("!", "~-."):
            e, s = self.chain_end(k + 1)
            return e, True
        if t.match is not None and t.match > k:
            e = t.match
        elif t.kind in ("id", "num", "str"):
            e = k
            if t.kind == "id" and self.text(k + 1) == "(":
                e, simple = T[k + 1].match, self.is_value_name(k)
        else:
            return k, t.kind == "coord" and False
        while e + 1 < n:
            nx = self.text(e + 1)
            if nx == "." and e + 2 < n and T[e + 2].kind == "id":
                e, simple = e + 2, True
                if self.text(e + 1) == "(":
                    e, simple = T[e + 1].match, False
            elif nx == "[" and T[e].kind != "num":
                e, simple = T[e + 1].match, True
            else:
                break
        return e, simple

    def is_value_name(self, k):
        """`f()` where f has parameters: the function itself."""
        o = k + 1
        return (self.toks[o].match == o + 1
                and self.known.get(self.text(k), 0) > 0)

    def is_simple(self, a, b):
        if self.toks[a].text == "-" or self.toks[a].kind in ("sel", "coord"):
            return False
        e, simple = self.chain_end(a)
        return e == b and simple

    def call(self, k):
        """The call of the name at [k]; [k + 1] is its `(`."""
        o = k + 1
        c = self.toks[o].match
        name = self.text(k)
        args = split(self.toks, o)
        ctor = name[0].isupper() and self.text(k - 1) != "."
        piped = self.text(k - 1) == "|>"
        if not args:
            if self.is_value_name(k) and not piped:
                self.drop(o), self.drop(c)
            elif self.toks[o].start == self.toks[k].end:
                self.toks[o].pre = " " + self.toks[o].pre
            return
        if ctor and len(args) > 1:
            if self.toks[o].start == self.toks[k].end:
                self.toks[o].pre = " " + self.toks[o].pre
            return
        if len(args) == 1 and not self.is_simple(*args[0]):
            # `f(a + b)`: these parentheses stay.
            if self.toks[o].start == self.toks[k].end:
                self.toks[o].pre = " " + self.toks[o].pre
            return
        self.drop(o), self.drop(c)
        self.toks[o].new = " "
        for i, (a, b) in enumerate(args):
            if not self.is_simple(a, b):
                self.wrap(a, b)
            if i:
                self.toks[a - 1].new = " "        # the comma

    def pipe(self, k):
        """`x |> f(a)` passed x first: rewrite to `f x a`."""
        T = self.toks
        p = k - 1
        lo = p - 1
        # one operand to the left: back over postfixes and names
        while True:
            if T[lo].match is not None and T[lo].match < lo:
                lo = T[lo].match
                if lo and (T[lo - 1].kind == "id" or self.text(lo - 1) in (")", "]")) \
                        and self.text(lo) in ("(", "["):
                    lo -= 1
                    continue
            if lo > 1 and self.text(lo - 1) == ".":
                lo -= 2
                continue
            if self.text(lo - 1) == "|>":       # `x |> g |> f(a)`
                lo -= 2
                continue
            break
        before = self.text(lo - 1) if lo else ""
        if before in ("+", "-", "*", "/", "%", "=", "::", "&&", "||", "<",
                      ">", "<=", ">=", "@", "!"):
            self.warnings.append(T[k].start)
        head = T[k].text
        name = T[lo]
        self.drop(p)
        T[k].new = T[k + 1].new = ""
        simple = self.is_simple(lo, p - 1)
        name.pre = head + " " + ("" if simple else "(") + name.pre
        if not simple:
            T[p - 1].post += ")"

    def expressions(self):
        T, n = self.toks, len(self.toks)
        # calls
        for k in range(n - 1):
            if T[k].kind == "id" and self.text(k + 1) == "(" and k not in self.done:
                self.call(k)
                c = T[k + 1].match
                if self.text(k - 1) == "|>" and split(T, k + 1):
                    self.pipe(k)
        # what a call or postfix now needs parentheses for
        for k in range(n):
            t = T[k]
            starts = (t.kind in ("id", "num", "str")
                      or (t.match is not None and t.match > k and t.text != "begin"))
            if not starts or self.text(k - 1) == "." or k in self.done:
                continue
            if t.text == "(" and k and (T[k - 1].kind == "id" or k - 1 in self.done):
                continue
            if t.text == "[" and k and (T[k - 1].kind == "id"
                                        or self.text(k - 1) in (")", "]", "|]", "}")):
                continue
            # calls inside the chain that something follows
            e, simple = k, True
            if t.match is not None and t.match > k:
                e = t.match
            elif t.kind == "id" and self.text(k + 1) == "(":
                e, simple = T[k + 1].match, self.is_value_name(k)
            while e + 1 < n:
                nx = self.text(e + 1)
                if nx == "." and e + 2 < n and T[e + 2].kind == "id":
                    if not simple:
                        self.wrap(k, e)
                    e, simple = e + 2, True
                    if self.text(e + 1) == "(":
                        e, simple = T[e + 1].match, False
                elif nx == "[" and t.kind != "num":
                    if not simple:
                        self.wrap(k, e)
                    if T[e + 1].start != T[e].end:      # `xs [0]`
                        self.warnings.append(T[e].start)
                    e, simple = T[e + 1].match, True
                else:
                    break
            prev = self.text(k - 1)
            postfixed = e > k and (T[e].kind == "id" or T[e].text == "]") and \
                not (t.match == e)
            if prev in ("!", "~-.") and (not simple or postfixed):
                self.wrap(k, e)
            elif (prev in ("ref", "lnot")
                  or prev == "{" and self.text(e + 1) == "with") and not simple:
                self.wrap(k, e)
        for k in range(n - 2):
            if self.text(k) in ("ref", "lnot") and self.text(k + 1) == "-":
                self.wrap(k + 1, self.chain_end(k + 2)[0])

    # -- types -------------------------------------------------------
    def types(self):
        T, n = self.toks, len(self.toks)
        for k in range(n):
            t = T[k]
            if t.text == "ref" and self.text(k + 1) in ("int", "bool") \
                    and T[k + 1].kind == "op":
                T[k].new, T[k + 1].new = T[k + 1].text, "ref"
            if t.text == "(" and t.match and self.text(t.match + 1) == "->" and \
                    self.text(k - 1) in (":", "of", "(", "=", ",", "->", "*"):
                parts = split(T, k)
                if not parts:
                    T[k].new, T[t.match].new = "unit", ""
                elif len(parts) > 1:
                    self.drop(k), self.drop(t.match)
                    for a, b in parts:
                        depth_arrow = any(
                            self.text(j) == "->" for j in self.level(a, b))
                        if depth_arrow:
                            self.wrap(a, b)
                    for a, _ in parts[1:]:
                        T[a - 1].new = " ->"

    def level(self, a, b):
        k = a
        while k <= b:
            yield k
            m = self.toks[k].match
            k = m + 1 if m is not None and m > k else k + 1

    # -- definitions -------------------------------------------------
    def params(self, o):
        """`(x: int, y)` at [o] -> `(x : int) y`."""
        T = self.toks
        c = T[o].match
        parts = split(T, o)
        if not parts:
            return
        self.drop(c)
        T[o].new = ""
        for i, (a, b) in enumerate(parts):
            if i:
                T[a - 1].new = "" if self.space_after(a - 1) else " "
            if b > a:
                self.wrap(a, b)
                if self.text(a + 1) == ":" and T[a + 1].start == T[a].end:
                    T[a + 1].pre = " "

    def space_after(self, k):
        return self.src[self.toks[k].end:self.toks[k].end + 1].isspace()

    def definitions(self):
        T, n = self.toks, len(self.toks)
        for k in range(n):
            w = T[k].text
            if T[k].kind != "op":
                continue
            if w == "val" and T[k + 1].kind == "id":
                T[k].new = "let"
            if w == "fun" and self.text(k + 1) == "(" and self.text(k - 1) != "region":
                if split(T, k + 1) and self.text(T[k + 1].match + 1) == "->":
                    self.params(k + 1)
                    if T[k + 1].start == T[k].end:
                        T[k + 1].new = " "
            named = k + 2 < n and T[k + 1].kind == "id" and T[k + 2].text == "("
            if w in ("fun", "let", "rec", "and") and named:
                self.done.add(k + 1)
                self.params(k + 2)
                if T[k + 2].start == T[k + 1].end:
                    if T[k + 2].new == "":
                        T[k + 2].new = " "
                    else:
                        T[k + 2].pre = " "
                close = T[k + 2].match
                if self.text(close + 1) == ":" and T[close + 1].start == T[close].end:
                    T[close + 1].pre = " "
                if w == "fun":
                    end = next((j for j in range(k + 1, n)
                                if T[j].text in ("fun", "val", "type", "pub")
                                and self.at_line_start(j)), n)
                    rec = any(T[j].kind == "id" and T[j].text == T[k + 1].text
                              for j in range(close + 1, end))
                    T[k].new = "let rec" if rec else "let"

    def at_line_start(self, k):
        s = self.toks[k].start
        return s == 0 or self.src[s - 1] == "\n"

    # -- result ------------------------------------------------------
    def edits(self):
        """[(start, end, text)] over the source, in order."""
        self.definitions()
        self.types()
        self.expressions()
        out = []
        for t in self.toks:
            if t.pre:
                out.append((t.start, t.start, t.pre))
            if t.new is not None:
                s, e, new = t.start, t.end, t.new
                if new.strip() == "":
                    # no double or trailing blanks where a token went
                    after = self.src[e:e + 1]
                    before = self.src[s - 1:s]
                    if new == " " and (after.isspace() or before.isspace()):
                        new = ""
                    if new == "" and before == " " and (after in " \n);,]|" or not after):
                        line = self.src.rfind("\n", 0, s) + 1
                        if self.src[line:s].strip():
                            s -= 1
                out.append((s, e, new))
            if t.post:
                out.append((t.end, t.end, t.post))
        return out


def apply(src, edits):
    out, i = [], 0
    for s, e, new in edits:
        s = max(s, i)
        out.append(src[i:s])
        out.append(new)
        i = max(e, i)
    out.append(src[i:])
    return "".join(out)


def convert(src, known=None):
    c = Converter(src, known)
    out = apply(src, c.edits())
    return out, c.warnings


# -- MCaml inside other files ----------------------------------------------

OLD = re.compile(r"\bfun\s+[a-z_]\w*\s*\(|^\s*val\s+\w+\s*=", re.M)
ESC = {"n": "\n", "t": "\t", '"': '"', "\\": "\\", "'": "'"}


def convert_mapped(raw, pieces, known=None):
    """Convert the text whose characters come from [pieces], a list of
    (char, raw start, raw end); returns edits over [raw]."""
    text = "".join(p[0] for p in pieces)
    c = Converter(text, known)
    out = []
    for s, e, new in c.edits():
        if s == e:
            at = pieces[s][1] if s < len(pieces) else pieces[-1][2]
            if s and s < len(pieces) and new.endswith(")"):
                at = pieces[s - 1][2]
            out.append((at, at, new))
        else:
            for i in range(s, e):
                out.append((pieces[i][1], pieces[i][2], new if i == s else ""))
    return out


def literal_pieces(raw, start, end, ocaml):
    """(char, start, end) for the body of the string literal raw[start:end]."""
    out, i = [], start
    while i < end:
        if raw[i] == "\\":
            n = raw[i + 1]
            if n == "\n":
                j = i + 2
                while ocaml and j < end and raw[j] in " \t":
                    j += 1
                i = j
                continue
            out.append((ESC.get(n, "?"), i, i + 2))
            i += 2
        else:
            out.append((raw[i], i, i + 1))
            i += 1
    return out


STRING_PY = re.compile(
    r'(?P<skip>\#[^\n]*)|(?P<pre>(?<![A-Za-z0-9_])[rbfRBF]{0,2})(?P<q>"""|\'\'\'|"|\')'
    r'(?P<body>(?:\\.|(?!(?P=q)).)*)(?P=q)', re.S)
STRING_ML = re.compile(
    r"(?P<skip>\(\*.*?\*\)|'(?:\\.|[^'\\])')|(?P<pre>)(?P<q>\")(?P<body>(?:\\.|[^\"\\])*)\"", re.S)


def convert_strings(raw, ocaml):
    """Convert each group of adjacent string literals that holds old code."""
    rx = STRING_ML if ocaml else STRING_PY
    groups, last = [], None
    for m in rx.finditer(raw):
        if m.group("skip") is not None:
            continue
        glue = last is not None and not ocaml and raw[last:m.start()].strip() == ""
        if not glue:
            groups.append([])
        groups[-1].append(m)
        last = m.end()
    edits, notes = [], []
    for g in groups:
        pieces = []
        for m in g:
            pieces += literal_pieces(raw, m.start("body"), m.end("body"), ocaml)
        text = "".join(p[0] for p in pieces)
        line = raw.count("\n", 0, g[0].start()) + 1
        if not OLD.search(text):
            continue
        if any("f" in m.group("pre").lower() for m in g):
            notes.append(f"{line}: f-string, convert by hand")
            continue
        try:
            edits += convert_mapped(raw, pieces)
        except (ValueError, IndexError, TypeError) as e:
            notes.append(f"{line}: {e}")
    return apply(raw, edits), notes


def convert_md(raw):
    def fence(m):
        return m.group(1) + convert(m.group(2))[0] + m.group(3)
    return re.sub(r"(```(?:ocaml|mcaml)\n)(.*?)(```)", fence, raw, flags=re.S), []


def includes(path, src, seen):
    known = {}
    for m in re.finditer(r'^\s*include\s+"([^"]+)"', src, re.M):
        p = os.path.normpath(os.path.join(os.path.dirname(path), m.group(1)))
        if p not in seen and os.path.exists(p):
            seen.add(p)
            text = open(p).read()
            known.update(includes(p, text, seen))
            known.update(arities(text))
    return known


def convert_file(path):
    raw = open(path).read()
    ext = os.path.splitext(path)[1]
    if ext in (".py", ".ml"):
        return raw, *convert_strings(raw, ext == ".ml")
    if ext == ".md":
        return raw, *convert_md(raw)
    out, warnings = convert(re.sub(r"^(\s*)include(?=\s+\")", r"\1       ", raw,
                                   flags=re.M), includes(path, raw, set()))
    # include lines hold nothing to convert; put them back
    lines = out.split("\n")
    for i, l in enumerate(raw.split("\n")):
        if re.match(r'\s*include\s+"', l):
            lines[i] = l
    return raw, "\n".join(lines), [
        f"{raw.count(chr(10), 0, w) + 1}: check the operator precedence here"
        for w in warnings]


def main(argv):
    show = "--print" in argv
    files = [a for a in argv if not a.startswith("--")]
    if not files:
        print(__doc__)
        return 2
    for f in files:
        raw, out, notes = convert_file(f)
        for n in notes:
            print(f"{f}:{n}", file=sys.stderr)
        if show:
            sys.stdout.write(out)
        elif out != raw:
            with open(f, "w") as fh:
                fh.write(out)
            print(f"converted {f}")
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
