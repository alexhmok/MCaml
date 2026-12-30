#!/usr/bin/env python3
"""Drive the MCaml language server (lsp/mcaml_lsp.exe) over stdio with a
scripted JSON-RPC session and check its answers (PRODUCTION_PLAN 6d).

Session: initialize -> didOpen of a document with a type error (expects
a located diagnostic) -> didChange fixing it (expects no diagnostics)
-> hover on a top-level function, a parameter, a let-bound local and a
pattern variable -> definition of a local, a parameter and a top-level
function -> a second document with an include and a parse error ->
shutdown/exit. Run from the repo root after `dune build`; exits 0 when
every check passes. verify_canary.py runs it.
"""
import json
import os
import subprocess
import sys
import tempfile

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
SERVER = os.environ.get("MCAML_LSP") or os.path.join(
    ROOT, "_build", "default", "lsp", "mcaml_lsp.exe")

failures = []


def check(cond, what):
    if not cond:
        failures.append(what)
        print(f"FAIL {what}")


class Client:
    def __init__(self):
        self.p = subprocess.Popen([SERVER], stdin=subprocess.PIPE,
                                  stdout=subprocess.PIPE)
        self.next_id = 0
        self.pending = []  # notifications received while awaiting a reply

    def send(self, obj):
        # raw UTF-8 on the wire, as editors send it
        body = json.dumps(obj, ensure_ascii=False).encode()
        self.p.stdin.write(b"Content-Length: %d\r\n\r\n" % len(body) + body)
        self.p.stdin.flush()

    def recv(self):
        length = None
        while True:
            line = self.p.stdout.readline()
            if not line:
                raise EOFError("server closed stdout")
            line = line.strip()
            if not line:
                break
            k, _, v = line.partition(b":")
            if k.strip().lower() == b"content-length":
                length = int(v)
        return json.loads(self.p.stdout.read(length))

    def raw(self, data):
        self.p.stdin.write(data)
        self.p.stdin.flush()

    def request(self, method, params):
        self.next_id += 1
        rid = self.next_id
        self.send({"jsonrpc": "2.0", "id": rid, "method": method,
                   "params": params})
        while True:
            m = self.recv()
            if m.get("id") == rid and "method" not in m:
                return m
            self.pending.append(m)

    def reply(self):
        """Next response (id-carrying, no method), keeping notifications."""
        while True:
            m = self.recv()
            if "method" not in m:
                return m
            self.pending.append(m)

    def notify(self, method, params):
        self.send({"jsonrpc": "2.0", "method": method, "params": params})

    def diagnostics(self, uri):
        """Next publishDiagnostics for uri (one is sent per open/change)."""
        while True:
            m = self.pending.pop(0) if self.pending else self.recv()
            if (m.get("method") == "textDocument/publishDiagnostics"
                    and m["params"]["uri"] == uri):
                return m["params"]["diagnostics"]


BROKEN = """\
let add (a : int) (b : int) : int = a + b

let main () : int =
  let total = add 1 true in
  total
"""

FIXED = """\
let add (a : int) (b : int) : int = a + b

type shape = Circle of int | Square of int

let area (s : shape) : int =
  match s with
  | Circle r -> r * r * 3
  | Square w -> w * w

let main () : int =
  let total = add 1 2 in
  let n = area (Circle total) in
  total + n
"""


def pos(text, needle, nth=0, offset=0):
    """(line, character) of the nth occurrence of needle, plus offset."""
    i = -1
    for _ in range(nth + 1):
        i = text.index(needle, i + 1)
    i += offset
    line = text.count("\n", 0, i)
    return line, i - (text.rfind("\n", 0, i) + 1)


def at(uri, text, needle, nth=0, offset=0):
    line, ch = pos(text, needle, nth, offset)
    return {"textDocument": {"uri": uri},
            "position": {"line": line, "character": ch}}


def hover_text(c, uri, text, needle, nth=0, offset=0):
    r = c.request("textDocument/hover", at(uri, text, needle, nth, offset))
    res = r.get("result")
    return res and res["contents"]["value"]


def definition(c, uri, text, needle, nth=0, offset=0):
    r = c.request("textDocument/definition",
                  at(uri, text, needle, nth, offset))
    res = r.get("result")
    if not res:
        return None
    s = res["range"]["start"]
    return (s["line"], s["character"])


def utf16_col(line_text, byte_col):
    """UTF-16 code units in the first byte_col bytes of line_text."""
    prefix = line_text.encode()[:byte_col].decode()
    return len(prefix.encode("utf-16-le")) // 2


def open_doc(c, uri, text, version=1):
    c.notify("textDocument/didOpen", {"textDocument": {
        "uri": uri, "languageId": "mcaml", "version": version,
        "text": text}})
    return c.diagnostics(uri)


def check_7a(c, tmp):
    # 7a. Non-ASCII text: positions are UTF-16 code units by default.
    # The comment holds a 2-byte, a 3-byte and a 4-byte (surrogate pair)
    # character, so bytes and UTF-16 units differ by 1 + 2 + 2.
    text = "let f (abc : int) : int = (* \u00e9 \u2014 \U0001d11e *) abc + true\n"
    uri = "file://" + os.path.join(tmp, "utf.mcaml")
    d = open_doc(c, uri, text)
    plus = text.index("+")
    check(len(d) == 1 and d[0]["range"]["start"]
          == {"line": 0, "character": utf16_col(text, len(text[:plus].encode()))}
          and d[0]["range"]["start"]["character"] == plus + 1,
          f"UTF-16 diagnostic column at '+' (got {d})")
    abc = text.index("abc +")
    u16 = len(text[:abc].encode("utf-16-le")) // 2
    r = c.request("textDocument/hover", {"textDocument": {"uri": uri},
                  "position": {"line": 0, "character": u16 + 1}})
    res = r.get("result")
    check(res is not None and "abc : int" in res["contents"]["value"]
          and res["range"]["start"]["character"] == u16,
          f"hover at abc's UTF-16 column (got {res})")
    r = c.request("textDocument/definition", {"textDocument": {"uri": uri},
                  "position": {"line": 0, "character": u16}})
    res = r.get("result")
    check(res is not None and res["range"]["start"]["character"] == 7,
          f"definition from a UTF-16 column (got {res})")


def check_7b(c, tmp):
    # 7b. A lexer error on a multibyte character stays valid UTF-8
    # (recv's json.loads would raise on invalid UTF-8).
    uri_e = "file://" + os.path.join(tmp, "lexerr.mcaml")
    d = open_doc(c, uri_e, "let main () : int = \u00e9\n")
    check(len(d) == 1 and "Lexer" in d[0]["message"]
          and "\ufffd" in d[0]["message"],
          f"lexer error message is sanitized UTF-8 (got {d})")


def check_7c(c, tmp):
    uri = "file://" + os.path.join(tmp, "utf.mcaml")
    open_doc(c, uri, "let f (abc : int) : int = abc\n")
    u16 = 26
    # 7c. Malformed input: answered with JSON-RPC errors, server survives.
    def bad(data, code, what):
        c.raw(data)
        m = c.reply()
        check(m.get("error", {}).get("code") == code and m.get("id") is None,
              f"{what}: error {code} (got {m})")
    bad(b"Content-Length: 9\r\n\r\n{not json", -32700, "invalid JSON")
    bad(b"Content-Length: 5\r\n\r\n[1,2]", -32600, "JSON array body")
    bad(b'Content-Length: 3\r\n\r\n"x"', -32600, "JSON string body")
    bad(b"Content-Length: -5\r\n\r\n", -32700, "negative Content-Length")
    # non-numeric length: the body cannot be skipped; the server must
    # resynchronize on the next frame's header
    body = b'{"jsonrpc":"2.0","id":99,"method":"shutdown"}'
    bad(b"Content-Length: abc\r\n\r\n" + body, -32700,
        "non-numeric Content-Length")
    m = c.request("textDocument/hover", {"textDocument": {"uri": uri},
                  "position": {"line": 0, "character": u16}})
    check("result" in m and m["result"] is not None,
          f"server answers after a non-numeric Content-Length (got {m})")
    c.send({"jsonrpc": "2.0", "id": 7, "method": 5})
    m = c.reply()
    check(m.get("error", {}).get("code") == -32600 and m.get("id") == 7,
          f"non-string method: invalid request (got {m})")
    m = c.request("textDocument/hover", {"textDocument": {"uri": uri}})
    check(m.get("error", {}).get("code") == -32600,
          f"hover without a position: invalid params (got {m})")
    m = c.request("workspace/symbol", {"query": ""})
    check(m.get("error", {}).get("code") == -32601,
          f"unknown method: method not found (got {m})")


def check_7d(c, tmp):
    # 7d. Reset between analyses: a name defined only in a previously
    # analyzed document is unbound here.
    open_doc(c, "file://" + os.path.join(tmp, "defs.mcaml"),
             "let only_in_defs () : int = 1\n")
    d = open_doc(c, "file://" + os.path.join(tmp, "uses.mcaml"),
                 "let main () : int = only_in_defs ()\n")
    check(len(d) == 1 and "unbound" in d[0]["message"],
          f"function from another document is unbound (got {d})")
    # a global val: build_sigs does not clear global_vals, so this one
    # needs Typing.reset (and Knormal.reset for its storage binding)
    open_doc(c, "file://" + os.path.join(tmp, "vals.mcaml"),
             "let only_in_vals = [| 1; 2 |]\nlet g () : int = 0\n")
    d = open_doc(c, "file://" + os.path.join(tmp, "usev.mcaml"),
                 "let main () : int = only_in_vals.(0)\n")
    check(len(d) == 1 and "Undefined variable" in d[0]["message"],
          f"val from another document is unbound (got {d})")


def check_7e(c, tmp):
    # 7e. Errors main.ml raises after typing: Q16.16 global range
    # (Global_vals) and knormal rejections.
    text = "let lut = [| 40000.0 |]\nlet main () : int = 0\n"
    d = open_doc(c, "file://" + os.path.join(tmp, "q16.mcaml"), text)
    check(len(d) == 1 and "Q16.16" in d[0]["message"]
          and d[0]["range"]["start"] == {"line": 0, "character": 4},
          f"Q16.16 range error at the val name (got {d})")
    text = "let main () : int =\n  let r = ref 1 in\n  let s = r in\n  s := to_int 50000.0;\n  !s\n"
    d = open_doc(c, "file://" + os.path.join(tmp, "kref.mcaml"), text)
    check(len(d) == 1 and "is out of range" in d[0]["message"]
          and d[0]["range"]["start"] == {"line": 3, "character": 7},
          f"error inside an assignment located (got {d})")
    text = "type t = { a : int }\nlet f (r : t) =\n  r.a <- 1\n"
    d = open_doc(c, "file://" + os.path.join(tmp, "kidx.mcaml"), text)
    check(len(d) == 1 and "cannot be changed" in d[0]["message"]
          and d[0]["range"]["start"] == {"line": 2, "character": 6},
          f"assignment to an immutable field located (got {d})")
    text = "let main () : int =\n  let unused = 1 in\n  2\n"
    d = open_doc(c, "file://" + os.path.join(tmp, "warn.mcaml"), text)
    check(len(d) == 1 and "is never used" in d[0]["message"]
          and d[0]["severity"] == 2
          and d[0]["range"] == {"start": {"line": 1, "character": 6},
                                "end": {"line": 1, "character": 12}},
          f"unused name is a warning at the name (got {d})")


def check_7f(c, tmp):
    uri = "file://" + os.path.join(tmp, "utf.mcaml")
    # 7f. A client offering utf-8 positions gets byte columns.
    c2 = Client()
    r = c2.request("initialize", {"processId": None, "capabilities": {
        "general": {"positionEncodings": ["utf-8", "utf-16"]}}})
    check(r["result"]["capabilities"].get("positionEncoding") == "utf-8",
          f"utf-8 position encoding negotiated (got {r['result']})")
    text = "let f (abc : int) : int = (* \u00e9 \u2014 \U0001d11e *) abc + true\n"
    d = open_doc(c2, uri, text)
    check(len(d) == 1 and d[0]["range"]["start"]["character"]
          == len(text[:text.index("+")].encode()),
          f"utf-8 diagnostic column is a byte offset (got {d})")
    c2.request("shutdown", None)
    c2.notify("exit", None)
    c2.p.wait(timeout=10)




def check_7g(c, tmp):
    # 7g. Percent-encoded URIs: the document's URI is decoded to find
    # its include, and the included file's URI is encoded.
    from urllib.parse import quote
    d = os.path.join(tmp, "dir with space \u00e9")
    os.makedirs(d, exist_ok=True)
    with open(os.path.join(d, "lib#1.mcaml"), "w") as f:
        f.write("let twice (x : int) : int = x * 2\n")
    uri = "file://" + quote(os.path.join(d, "main.mcaml"))
    text = 'include "lib#1.mcaml"\nlet go () : int = twice 3\n'
    diags = open_doc(c, uri, text)
    check(diags == [], f"include next to a percent-encoded URI (got {diags})")
    r = c.request("textDocument/definition", at(uri, text, "twice"))
    res = r.get("result") or {}
    want = "file://" + quote(os.path.join(d, "lib#1.mcaml"))
    check(res.get("uri") == want,
          f"included-file URI is percent-encoded {want} (got {res})")


def check_7h(c, tmp):
    # 7h. Names bound by `let .. and ..`, short record fields and
    # patterns with a type; a top-level statement.
    uri = "file://" + os.path.join(tmp, "everyday.mcaml")
    text = ("type p = { wide : int; tall : int }\n"
            "let area { wide; tall } = wide * tall\n"
            "let go () : int =\n"
            "  let wide = 1 and tall = 2 in\n"
            "  let ((first : int), _) = (wide, 3) in\n"
            "  area { wide; tall } + first\n"
            "let () = assert (go () = 3)\n"
            "let rec size = function [first; _] -> first | l -> size l\n")
    d = open_doc(c, uri, text)
    check(d == [], f"everyday forms: no diagnostics (got {d})")
    lines = text.split("\n")

    def target(line, word):
        r = c.request("textDocument/definition", {
            "textDocument": {"uri": uri},
            "position": {"line": line, "character": lines[line].index(word)}})
        s = ((r.get("result") or {}).get("range") or {}).get("start") or {}
        return s.get("line"), s.get("character")
    check(target(5, "tall") == (3, lines[3].index("tall")),
          f"a short field leads to its variable (got {target(5, 'tall')})")
    check(target(5, "first") == (4, lines[4].index("first")),
          f"a name in an annotated pattern (got {target(5, 'first')})")
    check(target(6, "go") == (2, lines[2].index("go")),
          f"a call in a top-level statement (got {target(6, 'go')})")
    at = lines[7].rindex("first")
    r = c.request("textDocument/definition", {
        "textDocument": {"uri": uri}, "position": {"line": 7, "character": at}})
    s = (r.get("result") or {}).get("range", {}).get("start")
    check(s == {"line": 7, "character": lines[7].index("first")},
          f"a name in a list pattern of `let f = function` (got {s})")


def check_7i(c, tmp):
    # 7i. Strings, chars and printing.
    uri = "file://" + os.path.join(tmp, "text.mcaml")
    text = ("let greet (who : string) (n : int) : string =\n"
            "  let mark = if who = \"\u00e9\" then '?' else who.[0] in\n"
            "  let line = \"hi \" ^ who ^ String.make n mark in\n"
            "  Printf.printf \"%s, %d\\n\" line n;\n"
            "  match line with \"\" -> \"none\" | rest -> rest\n")
    d = open_doc(c, uri, text)
    check(d == [], f"strings: no diagnostics (got {d})")
    for word, nth, want in (("mark", 1, "char"), ("line", 2, "string"),
                            ("who", 2, "string"), ("rest", 1, "string")):
        h = hover_text(c, uri, text, word, nth)
        check(h is not None and f": {want}" in h, f"hover on {word}: {h}")
    lines = text.split("\n")
    r = c.request("textDocument/definition", {
        "textDocument": {"uri": uri},
        "position": {"line": 3, "character": lines[3].index("line")}})
    s = (r.get("result") or {}).get("range", {}).get("start")
    check(s == {"line": 2, "character": lines[2].index("line")},
          f"an argument of printf leads to its definition (got {s})")
    for bad, what in (("let f (s : string) : int = s + 1\n", "string"),
                      ("let f () = print_int \"a\"\n", "string"),
                      ("let f () = Printf.printf \"%q\" 1\n", "%q"),
                      ("let f (c : char) = match c with 'a' -> 1\n", "match")):
        d = open_doc(c, uri, bad, 2)
        check(len(d) == 1 and what in d[0]["message"]
              and d[0]["range"]["start"]["line"] == 0,
              f"one diagnostic naming {what}: {d}")


def new_client():
    c = Client()
    c.request("initialize", {"processId": None, "rootUri": None,
                             "capabilities": {}})
    c.notify("initialized", {})
    return c


def more_checks(tmp):
    """Each section on a fresh server, so one failure cannot mask the
    next (an invalid-UTF-8 reply, say, aborts its own section only)."""
    for name, fn in [("7a", check_7a), ("7b", check_7b), ("7c", check_7c),
                     ("7d", check_7d), ("7e", check_7e), ("7f", check_7f), ("7g", check_7g),
                     ("7h", check_7h), ("7i", check_7i)]:
        c = new_client()
        try:
            fn(c, tmp)
        except Exception as e:
            check(False, f"section {name} raised {type(e).__name__}: {e}")
        c.p.kill()
        c.p.wait()


def main():
    if not os.path.exists(SERVER):
        print(f"FAIL {SERVER} not built (run dune build)")
        return 1
    # Without yojson, lsp/dune builds a stub (exit 2 with a message).
    probe = subprocess.run([SERVER], stdin=subprocess.DEVNULL,
                           capture_output=True)
    if b"built without yojson" in probe.stderr:
        if os.environ.get("MCAML_REQUIRE_LSP") == "1":
            print("FAIL test_lsp: server built without yojson")
            return 1
        print("test_lsp: SKIP (server built without yojson)")
        return 0
    tmp = tempfile.mkdtemp(prefix="mcaml_lsp_test_")
    path = os.path.join(tmp, "prog.mcaml")
    uri = "file://" + path
    c = Client()

    r = c.request("initialize", {"processId": None, "rootUri": None,
                                 "capabilities": {}})
    caps = r["result"]["capabilities"]
    check(caps.get("hoverProvider") and caps.get("definitionProvider"),
          "initialize advertises hover + definition")
    c.notify("initialized", {})

    # 1. didOpen with a type error -> one diagnostic at the bad call.
    c.notify("textDocument/didOpen", {"textDocument": {
        "uri": uri, "languageId": "mcaml", "version": 1, "text": BROKEN}})
    d = c.diagnostics(uri)
    check(len(d) == 1, f"broken doc has one diagnostic (got {d})")
    if d:
        line, ch = pos(BROKEN, "add 1 true")
        st = d[0]["range"]["start"]
        check((st["line"], st["character"]) == (line, ch),
              f"diagnostic at the call add 1 true {line}:{ch} (got {st})")
        check("Type Error" in d[0]["message"],
              f"diagnostic is a type error (got {d[0]['message']!r})")
        check(d[0]["severity"] == 1, "diagnostic severity is Error")

    # 2. didChange fixing it -> empty diagnostics.
    c.notify("textDocument/didChange", {
        "textDocument": {"uri": uri, "version": 2},
        "contentChanges": [{"text": FIXED}]})
    d = c.diagnostics(uri)
    check(d == [], f"fixed doc has no diagnostics (got {d})")

    # 3. hover.
    h = hover_text(c, uri, FIXED, "add 1 2")
    check(h is not None and "add : int -> int -> int" in h,
          f"hover on top-level fun add (got {h!r})")
    h = hover_text(c, uri, FIXED, "total", nth=0)
    check(h is not None and "total : int" in h,
          f"hover on let binder total (got {h!r})")
    h = hover_text(c, uri, FIXED, "total + n")
    check(h is not None and "total : int" in h,
          f"hover on use of total (got {h!r})")
    h = hover_text(c, uri, FIXED, "s with")
    check(h is not None and "s : shape" in h,
          f"hover on parameter s (got {h!r})")
    h = hover_text(c, uri, FIXED, "r * r", offset=4)
    check(h is not None and "r : int" in h,
          f"hover on pattern variable r (got {h!r})")
    h = hover_text(c, uri, FIXED, "a + b", offset=4)
    check(h is not None and "b : int" in h,
          f"hover on parameter use b (got {h!r})")

    # 4. definition.
    got = definition(c, uri, FIXED, "total + n")
    check(got == pos(FIXED, "total ="), f"definition of total (got {got})")
    got = definition(c, uri, FIXED, "+ n", offset=2)
    check(got == pos(FIXED, "n = area"), f"definition of n (got {got})")
    got = definition(c, uri, FIXED, "w * w", offset=4)
    check(got == pos(FIXED, "w ->"), f"definition of pattern var w (got {got})")
    got = definition(c, uri, FIXED, "area (Circle")
    check(got == pos(FIXED, "area (s"), f"definition of fun area (got {got})")
    got = definition(c, uri, FIXED, "a + b")
    check(got == pos(FIXED, "a : int"), f"definition of param a (got {got})")

    # 4b. local functions, or-/as-patterns, guards, type groups.
    text3 = ("type t = A of u and u = B | C of t\n"
             "let f (x : int) : int =\n"
             "  let k = 2 in\n"
             "  let rec go i acc = if i = 0 then acc else go (i - 1) (acc + k) in\n"
             "  match (go x 0, 1) with\n"
             "  | (1, y) | (y, 1) when y > 0 -> y\n"
             "  | (_, _) as whole -> (match whole with (a, _) -> a)\n")
    uri3 = "file://" + os.path.join(tmp, "syntax.mcaml")
    c.notify("textDocument/didOpen", {"textDocument": {
        "uri": uri3, "languageId": "mcaml", "version": 1, "text": text3}})
    d = c.diagnostics(uri3)
    check(d == [], f"new syntax has no diagnostics (got {d})")
    h = hover_text(c, uri3, text3, "go x")
    check(h is not None and "go : int -> int -> int" in h,
          f"hover on local function go, without its captures (got {h!r})")
    h = hover_text(c, uri3, text3, "whole with")
    check(h is not None and "int * int" in h, f"hover on as-name (got {h!r})")
    got = definition(c, uri3, text3, "go (i - 1")
    check(got == pos(text3, "go i acc"), f"definition of go (got {got})")
    got = definition(c, uri3, text3, "y > 0")
    check(got == pos(text3, "y) |"), f"definition of or-pattern y (got {got})")

    # 5. a second document: include resolved next to it; parse error.
    with open(os.path.join(tmp, "lib.mcaml"), "w") as f:
        f.write("let twice (x : int) : int = x * 2\n")
    path2 = os.path.join(tmp, "user.mcaml")
    uri2 = "file://" + path2
    text2 = 'include "lib.mcaml"\nlet go () : int = twice 3 +\n'
    c.notify("textDocument/didOpen", {"textDocument": {
        "uri": uri2, "languageId": "mcaml", "version": 1, "text": text2}})
    d = c.diagnostics(uri2)
    check(len(d) == 1 and "Parser Error" in d[0]["message"]
          and d[0]["range"]["start"]["line"] == 2,
          f"parse error at end of user.mcaml (got {d})")
    text2 = 'include "lib.mcaml"\nlet go () : int = twice 3 + 1\n'
    c.notify("textDocument/didChange", {
        "textDocument": {"uri": uri2, "version": 2},
        "contentChanges": [{"text": text2}]})
    d = c.diagnostics(uri2)
    check(d == [], f"included function resolves (got {d})")
    h = hover_text(c, uri2, text2, "twice")
    check(h is not None and "twice : int -> int" in h,
          f"hover on included function (got {h!r})")
    r = c.request("textDocument/definition", at(uri2, text2, "twice"))
    res = r.get("result") or {}
    check(res.get("uri") == "file://" + os.path.join(tmp, "lib.mcaml")
          and res["range"]["start"] == {"line": 0, "character": 4},
          f"definition in the included file (got {res})")

    # 6. re-analysis is independent: the first document re-checks clean
    # (stale typing tables would report e.g. a duplicate type shape).
    c.notify("textDocument/didChange", {
        "textDocument": {"uri": uri, "version": 3},
        "contentChanges": [{"text": FIXED}]})
    d = c.diagnostics(uri)
    check(d == [], f"re-analysis of the first doc is clean (got {d})")

    more_checks(tmp)

    r = c.request("shutdown", None)
    check("error" not in r, "shutdown")
    c.notify("exit", None)
    rc = c.p.wait(timeout=10)
    check(rc == 0, f"server exits 0 after shutdown (got {rc})")

    if failures:
        print(f"test_lsp: {len(failures)} check(s) failed")
        return 1
    print("test_lsp: all checks passed")
    return 0


if __name__ == "__main__":
    sys.exit(main())
