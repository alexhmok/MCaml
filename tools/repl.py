#!/usr/bin/env python3
"""MCaml REPL (PRODUCTION_PLAN 6e): evaluate expressions in the sim, or on
a real Minecraft server.

    python3 tools/repl.py [--include FILE.mcaml ...] [--chain-limit N]
                          [--max-ticks N] [--mcaml PATH]
                          [--server [--mc-version V] [--max-seconds S]]

Top-level definitions (`fun`, `val`, `type`, `include "..."`) accumulate
in the session; a definition that fails to compile is not added, and a
new definition of an existing name replaces the old one in place. Any
other input is an expression: it becomes the body of a temporary entry
function `__repl_eval`, the whole accumulated program is recompiled with
./mcaml into a temporary folder, and that function runs in sim/sim.py
(after `__globals_init`, as the canary harnesses do) in a fresh world.
`say` / `tellraw` output is printed, then the value:

    - : int = 3          int, bool and float (Q16.16) print as values
    (nothing)            unit
    - : string = "abc"
    - : int list = <not shown: heap value>

The result type is learned by compiling the expression once as
`let __repl_eval () : unit = …`: that either succeeds (unit) or fails
with "declared return type unit does not match body type T".

Input continues over several lines while the text so far ends in a
parse error at end of input (prompt `..`), and also while the next line
is indented or starts with `|` (scripted input peeks at it; at a terminal
a buffer whose last line is a `| …` arm waits for a blank line); a blank
line, or a trailing `;;`, submits it as is. Commands: :load FILE, :defs, :reset, :type EXPR,
:help, :quit. Prompts are printed only when stdin is a terminal, so
scripted sessions (`python3 tools/repl.py < session.txt`) work.

Compiler diagnostics in REPL input are re-pointed at the input that
holds the error: `<input N>:LINE:COL: …`, where N counts the inputs of
the session and LINE is relative to that input. Errors in included or
:load-ed files keep the compiler's own file:line:col.

The sim runs in a child process (a runaway non-tail recursion can't take
the REPL down) with maxCommandChainLength enforced per top-level run
(default: sim's, i.e. the packer's 10,000,000; MCAML_SIM_CHAIN_LIMIT or
--chain-limit override). A tick_guard-ed loop that yields with
`schedule … 1t` is resumed as later ticks, at most --max-ticks of them
(default 100); `$ret` is then the last value written, see the `$ret`
cross-tick caveat in CLAUDE.md.

With --server the same compiled program runs on a headless vanilla server
instead (tools/repl_server.py has the details): in the same fresh state
(scores, storage and entities cleared, `__globals_init` run), with
scheduled resumes on real game ticks until $busy is no longer 1.
`say` output is read back from the server log; `tellraw` output cannot be
shown (it is sent to players only). The server is the repo's test server
(verify/server/mcserver.py), started for the session and stopped at exit,
or used and left running if it already runs; it needs Java and the server
jar, and is not downloaded from here.
"""
from __future__ import annotations

import argparse
import json
import os
import re
import shutil
import signal
import subprocess
import sys
import tempfile

REPO = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
ENTRY = "__repl_eval"
SRC_NAME = "repl.mcaml"

# A top-level definition starts at column 0 with one of these. At the
# prompt, a `let` that an `in` closes is an expression (is_definition).
_DEF_START = re.compile(r"^(?:let\s|pub\s|type\s|include\s)")
_LET_WORD = re.compile(r'"(?:\\.|[^"\\])*"|\(\*.*?\*\)|\b(let|in)\b', re.S)
_NAME = [
    (re.compile(r"^(?:pub\s+)?let\s+(?:rec\s+)?([A-Za-z_][A-Za-z0-9_']*)"),
     "value"),
    (re.compile(r"^type\s+(?:'[A-Za-z_]\w*\s+|\([^)]*\)\s*)?"
                r"([A-Za-z_][A-Za-z0-9_']*)"), "type"),
    (re.compile(r"^include\s+\"([^\"]*)\""), "include"),
]
# `let () = e` and `let _ = e` run at once, like an expression.
_STATEMENT = re.compile(r"^let\s*(?:\(\s*\)|_(?![\w']))\s*[=:]")
_ASSERTION = re.compile(r"(\[MCaml\] (?:Assertion failed: )?)"
                        + re.escape(SRC_NAME) + r":(\d+)(.*)$", re.S)
_INCLUDE_LINE = re.compile(r'^(\s*include\s+")([^"]*)(".*)$')
_UNIT_MISMATCH = re.compile(
    r"declared return type unit does not match body type (.+?)\s*$")
_LOC = re.compile(r"^(.*?):(\d+):(\d+): (.*)$", re.S)


def strip_leading_comments(text: str) -> str:
    """[text] without leading whitespace and (nested) comments."""
    i = 0
    while True:
        while i < len(text) and text[i].isspace():
            i += 1
        if not text.startswith("(*", i):
            return text[i:]
        depth, i = 1, i + 2
        while i < len(text) and depth:
            if text.startswith("(*", i):
                depth, i = depth + 1, i + 2
            elif text.startswith("*)", i):
                depth, i = depth - 1, i + 2
            else:
                i += 1


def is_definition(text: str) -> bool:
    text = strip_leading_comments(text)
    if not _DEF_START.match(text):
        return False
    if text.startswith("let"):
        depth = 0
        for m in _LET_WORD.finditer(text):
            depth += {"let": 1, "in": -1}.get(m.group(1), 0)
            if depth == 0 and m.group(1):
                return False
    return True


def as_expression(text: str) -> str:
    """A top-level statement as the expression that runs it."""
    if (_STATEMENT.match(strip_leading_comments(text)) and is_definition(text)
            and len(split_definitions(text)) == 1):
        return text + "\nin ()"
    return text


def split_definitions(text: str) -> list[str]:
    """One chunk per top-level definition (each starts at column 0)."""
    chunks: list[list[str]] = []
    for line in text.split("\n"):
        if _DEF_START.match(line) or not chunks:
            chunks.append([line])
        else:
            chunks[-1].append(line)
    return ["\n".join(c).rstrip("\n") for c in chunks if "".join(c).strip()]


def def_key(chunk: str):
    body = strip_leading_comments(chunk)
    for rx, kind in _NAME:
        m = rx.match(body)
        if m:
            return (kind, m.group(1))
    return None


def absolutize_includes(text: str, base: str) -> str:
    """Includes typed at the prompt resolve against the REPL's cwd (the
    compiled file lives in a temporary folder)."""
    out = []
    for line in text.split("\n"):
        m = _INCLUDE_LINE.match(line)
        if m and not os.path.isabs(m.group(2)):
            line = m.group(1) + os.path.normpath(
                os.path.join(base, m.group(2))) + m.group(3)
        out.append(line)
    return "\n".join(out)


class Definition:
    def __init__(self, text: str, label: str, line0: int):
        self.text = text      # source text, as compiled
        self.label = label    # "<input N>" (or the file, for --include)
        self.line0 = line0    # line of [label] the text starts at (1-based)
        self.key = def_key(text)


class CompileResult:
    def __init__(self, ok: bool, outdir: str, message: str, segs: list):
        self.ok = ok
        self.segs = segs        # where each part of the program came from
        self.outdir = outdir
        self.message = message


class Repl:
    def __init__(self, mcaml: str, chain_limit: int | None,
                 max_ticks: int, out=sys.stdout, server=None):
        self.mcaml = mcaml
        self.chain_limit = chain_limit
        self.max_ticks = max_ticks
        self.out = out
        self.server = server    # repl_server.ServerBackend; None = the sim
        self.tmp = tempfile.mkdtemp(prefix="mcaml_repl_")
        self.n_compiles = 0
        self.n_inputs = 0
        self.base_defs: list[Definition] = []   # from --include
        self.defs: list[Definition] = []

    def close(self) -> None:
        shutil.rmtree(self.tmp, ignore_errors=True)

    def say(self, s: str) -> None:
        print(s, file=self.out, flush=True)

    # -- compiling ---------------------------------------------------
    def compile(self, defs: list[Definition], tail: str | None = None,
                tail_label: str = "", tail_line0: int = 1) -> CompileResult:
        """Compile [defs] (+ [tail], placed after them) as one program.
        The message has REPL locations; files land in a fresh folder."""
        self.n_compiles += 1
        # Keep only the previous build (evaluate may still run it).
        shutil.rmtree(os.path.join(self.tmp, f"c{self.n_compiles - 2}"),
                      ignore_errors=True)
        work = os.path.join(self.tmp, f"c{self.n_compiles}")
        os.makedirs(work)
        lines: list[str] = []
        segs: list[tuple[int, int, str, int]] = []  # start, n, label, line0
        parts = [(d.text, d.label, d.line0) for d in defs]
        if tail is not None:
            parts.append((tail, tail_label, tail_line0))
        for text, label, line0 in parts:
            tl = text.split("\n")
            segs.append((len(lines) + 1, len(tl), label, line0))
            lines += tl
        with open(os.path.join(work, SRC_NAME), "w") as f:
            f.write("\n".join(lines) + "\n")
        outdir = os.path.join(work, "out")
        r = subprocess.run([self.mcaml, SRC_NAME, "-o", "out"], cwd=work,
                           capture_output=True, text=True)
        if r.returncode == 0:
            return CompileResult(True, outdir, "", segs)
        return CompileResult(False, outdir,
                             self.relocate(r.stderr.strip(), segs), segs)

    @staticmethod
    def relocate_assertion(text: str, segs) -> str:
        m = _ASSERTION.match(text)
        if m:
            line = int(m.group(2))
            for start, n, label, line0 in segs:
                if start <= line < start + n:
                    return f"{m.group(1)}{label}:{line - start + line0}{m.group(3)}"
        return text

    @staticmethod
    def relocate(msg: str, segs) -> str:
        msg = msg.replace(f"fun {ENTRY}: ", "")
        m = _LOC.match(msg)
        if not m or m.group(1) != SRC_NAME:
            return msg
        line, col = int(m.group(2)), int(m.group(3))
        for start, n, label, line0 in segs:
            if start <= line < start + n:
                return f"{label}:{line - start + line0}:{col}: {m.group(4)}"
        last = segs[-1] if segs else None   # end of input
        if last is not None:
            return f"{last[2]}:{last[1] + last[3] - 1}: {m.group(4)}"
        return m.group(4)

    @staticmethod
    def wrap(expr: str, ret_type: str | None) -> str:
        # Header on its own line: the expression keeps its line/columns.
        ann = f" : {ret_type}" if ret_type else ""
        return f"let {ENTRY} (){ann} =\n{expr}"

    def all_defs(self) -> list[Definition]:
        return self.base_defs + self.defs

    # -- input completeness --------------------------------------------
    def incomplete(self, text: str) -> bool:
        """True iff [text] alone fails to parse only because it ends
        too early (more lines may complete it)."""
        if is_definition(text):
            src = text
        else:
            src = self.wrap(text, None)
        r = self.compile([], src, "<buffer>", 0)
        if r.ok:
            return False
        return ("unexpected end of input" in r.message
                or "not terminated" in r.message)

    # -- definitions -------------------------------------------------
    def define(self, text: str, label: str, line0: int = 1) -> bool:
        new = []
        offset = 0
        for chunk in split_definitions(text):
            # line of [chunk] within [text]
            idx = text.find(chunk, offset)
            ln = line0 + text.count("\n", 0, idx)
            offset = idx + len(chunk)
            d = Definition(chunk, label, ln)
            if d.key and d.key[0] == "value" and d.key[1] in (ENTRY, "init"):
                self.say(f"error: the name '{d.key[1]}' is reserved")
                return False
            new.append(d)
        candidate = list(self.defs)
        for d in new:
            pos = next((i for i, o in enumerate(candidate)
                        if d.key is not None and o.key == d.key), None)
            if pos is None:
                candidate.append(d)
            else:
                candidate[pos] = d
        r = self.compile(self.base_defs + candidate)
        if not r.ok:
            self.say(r.message)
            return False
        self.defs = candidate
        for d in new:
            if d.key is None:
                self.say("defined")
            elif d.key[0] == "include":
                self.say(f"included {d.key[1]}")
            else:
                self.say(f"defined {d.key[1]}")
        return True

    def load(self, path: str) -> bool:
        path = os.path.abspath(path)
        if not os.path.exists(path):
            self.say(f"error: no such file: {path}")
            return False
        return self.define(f'include "{path}"', f"<:load {path}>")

    # -- expressions ---------------------------------------------------
    def type_of(self, expr: str, label: str):
        """(type string, unit-probe CompileResult). type is None (and the
        result failed) when the expression has an error."""
        probe = self.compile(self.all_defs(), self.wrap(expr, "unit"),
                             label, 0)
        if probe.ok:
            return "unit", probe
        m = _UNIT_MISMATCH.search(probe.message)
        if m:
            return m.group(1), probe
        return None, probe

    def show_type(self, expr: str, label: str) -> None:
        ty, probe = self.type_of(expr, label)
        if ty is not None:
            self.say(f"- : {ty}")
            return
        # The probe's annotation may be what failed: report the plain
        # compile's diagnostic.
        r = self.compile(self.all_defs(), self.wrap(expr, None), label, 0)
        self.say(r.message if not r.ok else "- : <unknown>")

    def evaluate(self, expr: str, label: str) -> None:
        ty, probe = self.type_of(expr, label)
        if ty == "unit":
            build = probe
        else:
            build = self.compile(self.all_defs(), self.wrap(expr, None),
                                 label, 0)
            if not build.ok:
                self.say(build.message)
                return
        text_at = TEXT_AT.get(ty)
        if text_at:
            keep_strings(build.outdir)
        res = (self.server.run(build.outdir, ENTRY, text_at) if self.server
               else self.run(build.outdir, text_at))
        for kind, text in res.get("log", []):
            self.say(f"[{kind}] {self.relocate_assertion(text, build.segs)}")
        for note in res.get("notes", []):
            self.say(f"(note: {note})")
        if res.get("error"):
            self.say(f"error: {res['error']}")
            return
        if res.get("crash"):
            hint = (" (runaway recursion?)" if "RecursionError" in res["crash"]
                    else "")
            self.say(f"error: simulator failed: {res['crash']}{hint}")
            return
        if res.get("abort"):
            a = res["abort"]
            where = f" in {a['at']}" if a["at"] else ""
            self.say(f"error: maxCommandChainLength {a['limit']} exceeded"
                     f"{where}; evaluation stopped")
            return
        if res.get("pending"):
            self.say(f"error: still running after {res['pending']}; "
                     "evaluation stopped")
            return
        if res.get("stopped"):
            self.say("error: an assertion failed; evaluation stopped")
            return
        if res.get("ticks"):
            self.say(f"(note: yielded across {res['ticks']} tick(s); $ret is "
                     "the last value written)")
        shown = render(ty, res["ret"], res.get("text"))
        if shown:
            self.say(shown)

    def run(self, outdir: str, text_at: str | None = None) -> dict:
        cmd = [sys.executable, os.path.abspath(__file__), "--run-sim",
               outdir, ENTRY, "--max-ticks", str(self.max_ticks)]
        if text_at:
            cmd += ["--text-at", text_at]
        if self.chain_limit is not None:
            cmd += ["--chain-limit", str(self.chain_limit)]
        r = subprocess.run(cmd, capture_output=True, text=True)
        try:
            return json.loads(r.stdout.strip().splitlines()[-1])
        except (IndexError, ValueError):
            err = (r.stderr.strip().splitlines() or [f"exit {r.returncode}"])
            return {"crash": err[-1]}

    # -- the loop --------------------------------------------------------
    def command(self, line: str) -> bool:
        """Run a :command. False = quit."""
        cmd, _, arg = line[1:].strip().partition(" ")
        arg = arg.strip()
        if cmd in ("quit", "q"):
            return False
        if cmd in ("help", "h", "?"):
            self.say(HELP)
        elif cmd == "defs":
            for d in self.all_defs():
                self.say(d.text)
        elif cmd == "reset":
            self.defs = []
            self.say("definitions cleared")
        elif cmd == "load":
            if not arg:
                self.say("usage: :load FILE")
            else:
                self.load(arg)
        elif cmd in ("type", "t"):
            if not arg:
                self.say("usage: :type EXPR")
            else:
                self.n_inputs += 1
                self.show_type(arg, f"<input {self.n_inputs}>")
        else:
            self.say(f"unknown command :{cmd} (try :help)")
        return True

    def submit(self, text: str) -> None:
        if not text.strip():
            return
        self.n_inputs += 1
        label = f"<input {self.n_inputs}>"
        text = as_expression(text)
        if is_definition(text):
            self.define(absolutize_includes(text, os.getcwd()), label)
        else:
            self.evaluate(text, label)

    def loop(self, stream) -> None:
        tty = stream.isatty()
        if tty:
            try:
                import readline  # noqa: F401  (line editing)
            except ImportError:
                pass
        buf: list[str] = []
        ahead: list = []        # one line of lookahead (scripted input)

        def read(prompt: str):
            if ahead:
                return ahead.pop()
            if tty:
                return input(prompt)
            line = stream.readline()
            return None if line == "" else line.rstrip("\n")

        while True:
            prompt = "mcaml> " if not buf else "   ..> "
            try:
                line = read(prompt)
            except EOFError:
                line = None
            except KeyboardInterrupt:
                print(file=self.out)
                buf = []
                continue
            if line is None:
                if buf:
                    self.submit("\n".join(buf))
                return
            if not buf and line.strip().startswith(":"):
                if not self.command(line.strip()):
                    return
                continue
            if not buf and not line.strip():
                continue
            if not line.strip():            # blank line: submit as is
                self.submit("\n".join(buf))
                buf = []
                continue
            if line.rstrip().endswith(";;"):
                buf.append(line.rstrip()[:-2])
                self.submit("\n".join(buf))
                buf = []
                continue
            buf.append(line)
            text = "\n".join(buf)
            if self.incomplete(text):
                continue
            # It parses, but a match / sum type may go on with more
            # `| …` arms, `and` types (or indented lines): scripted input peeks at the
            # next line; at a terminal, a buffer ending in an arm waits
            # for a blank line.
            if tty:
                if line.lstrip().startswith("|"):
                    continue
            else:
                nxt = read("")
                if nxt is not None:
                    ahead.append(nxt)
                    if nxt.strip() and (nxt[0].isspace()
                                        or nxt.lstrip().startswith("|")
                                        or re.match(r"and\b", nxt)):
                        continue
            self.submit(text)
            buf = []


HELP = """\
  <expr>            evaluate (multi-line: continues while incomplete;
                    a blank line or a trailing ;; submits)
  let/type ...      add (or replace) a top-level definition
  let () = EXPR     evaluate EXPR (in a :load-ed file: before each input)
  include "FILE"    add an include
  :load FILE        include FILE (paths relative to the cwd)
  :defs             list the session's definitions
  :reset            drop every definition (--include files stay)
  :type EXPR        show an expression's type
  :quit             exit"""


def keep_strings(outdir: str) -> None:
    """Leave out the entry point's last step, which empties the heap: the
    result is a string in it."""
    for folder, _, names in os.walk(outdir):
        if "__str_reset.mcfunction" in names:
            open(os.path.join(folder, "__str_reset.mcfunction"), "w").close()


# Where the text of a result is, given $ret.
TEXT_AT = {"string": "mcaml:objpool cells[%d].s", "char": "mcaml:rt tab[%d].s"}


def render(ty: str | None, ret: int, text: str | None = None) -> str:
    if ty == "unit":
        return ""
    if ty == "char" and text is None and 0 <= ret < 256:
        text = chr(ret)         # no string operations, so no table
    if ty in ("string", "char") and text is not None:
        quote = '"' if ty == "string" else "'"
        out = "".join("\\" + c if c in (quote, "\\") else
                      {"\n": "\\n", "\t": "\\t"}.get(c, c) if c >= " " or c in "\n\t"
                      else f"\\{ord(c):03d}" for c in text)
        return f"- : {ty} = {quote}{out}{quote}"
    if ty == "int" or ty is None:
        return f"- : {ty or 'int'} = {ret}"
    if ty == "bool":
        return f"- : bool = {'true' if ret else 'false'}"
    if ty == "float":
        v = ret / 65536
        return f"- : float = {round(v, 5)!r}"
    return f"- : {ty} = <not shown: heap value>"


def run_sim(outdir: str, entry: str, chain_limit: int | None,
            max_ticks: int, text_at: str | None = None) -> dict:
    """Child-process side: run [entry] in a fresh world, ticks included."""
    sys.path.insert(0, os.path.join(REPO, "sim"))
    import sim
    sim.DIR = outdir
    w = sim.World() if chain_limit is None else sim.World(
        chain_limit=chain_limit if chain_limit > 0 else None)
    log: list = []

    class Say(list):
        def append(self, text):
            log.append(("say", text))
            super().append(text)

    class Chat(list):
        def append(self, text):
            log.append(("tellraw", str(text)))
            super().append(text)

    if os.path.exists(os.path.join(outdir, "__globals_init.mcfunction")):
        sim.run_function(w, "__globals_init")
        # It pauses too if it is larger than a tick's budget.
        while w.scores.get("$busy") == 1 and w.scheduled:
            todo, w.scheduled = w.scheduled, []
            for name in todo:
                sim.run_function(w, name)
    w.scores["$ret"] = 0        # a failed assertion unsets it
    w.say, w.chat = Say(), Chat()
    w.scheduled.clear()
    log.clear()
    res: dict = {}
    sim.run_function(w, entry)
    ticks = 0
    while w.scheduled and not w.chain_aborts and ticks < max_ticks:
        ticks += 1
        todo, w.scheduled = w.scheduled, []
        for name in todo:
            sim.run_function(w, name)
            if w.chain_aborts:
                break
    if w.chain_aborts:
        a = w.chain_aborts[0]
        res["abort"] = {"limit": a["limit"], "at": a["at"]}
    elif w.scheduled:
        res["pending"] = f"{max_ticks} ticks (--max-ticks)"
    elif "$ret" not in w.scores:
        res["stopped"] = True
    res.update(ret=w.scores.get("$ret", 0), log=log, ticks=ticks)
    if text_at and "$ret" in w.scores:
        found = sim.storage_get(w, *(text_at % res["ret"]).split())
        res["text"] = None if found is None else str(found)
    return res


def main() -> int:
    ap = argparse.ArgumentParser(
        description="MCaml REPL over sim/sim.py, or a real Minecraft server "
                    "(--server)")
    ap.add_argument("--include", action="append", default=[],
                    metavar="FILE", help="preload FILE (repeatable)")
    ap.add_argument("--chain-limit", type=int, default=None,
                    help="maxCommandChainLength per top-level run "
                         "(default: sim's; 0 = unlimited)")
    ap.add_argument("--max-ticks", type=int, default=100,
                    help="scheduled ticks to run before giving up "
                         "(default %(default)s)")
    ap.add_argument("--server", action="store_true",
                    help="run on a real headless Minecraft server "
                         "(verify/server/mcserver.py) instead of the sim; "
                         "needs Java and the downloaded server jar; say "
                         "output is shown, tellraw output is not")
    ap.add_argument("--mc-version", default=None, metavar="V",
                    help="--server: Minecraft version (default: "
                         "MCVERIFY_MC_VERSION, else mcserver.py's)")
    ap.add_argument("--max-seconds", type=float, default=60,
                    help="--server: wall-clock cap per evaluation "
                         "(default %(default)s)")
    ap.add_argument("--mcaml", default=os.path.join(REPO, "mcaml"),
                    help="compiler binary (default: ./mcaml of the repo)")
    ap.add_argument("--run-sim", nargs=2, metavar=("OUTDIR", "ENTRY"),
                    help=argparse.SUPPRESS)
    ap.add_argument("--text-at", default=None, help=argparse.SUPPRESS)
    a = ap.parse_args()
    if a.run_sim:
        res = run_sim(a.run_sim[0], a.run_sim[1], a.chain_limit, a.max_ticks,
                      a.text_at)
        print(json.dumps(res))
        return 0
    mcaml = os.path.abspath(a.mcaml)
    if not os.path.exists(mcaml):
        print(f"repl: compiler not found at {mcaml} (dune build; "
              "ln -s _build/default/src/main.exe mcaml)", file=sys.stderr)
        return 2
    server = None
    if a.server:
        import repl_server
        limit = a.chain_limit
        if limit is None:       # the sim backend's default
            sys.path.insert(0, os.path.join(REPO, "sim"))
            import sim
            limit = sim.World().chain_limit or 0
        server = repl_server.ServerBackend(a.mc_version, limit, a.max_ticks,
                                           a.max_seconds)
    repl = Repl(mcaml, a.chain_limit, a.max_ticks, server=server)
    # A killed REPL must not leave its server behind.
    for sig in (signal.SIGTERM, signal.SIGHUP):
        signal.signal(sig, lambda n, _f: sys.exit(128 + n))
    try:
        if server:
            why = server.start()
            if why:
                print(f"repl: --server: {why}", file=sys.stderr)
                return 2
        for path in a.include:
            p = os.path.abspath(path)
            d = Definition(f'include "{p}"', p, 1)
            r = repl.compile(repl.base_defs + [d])
            if not r.ok:
                print(r.message, file=sys.stderr)
                return 1
            repl.base_defs.append(d)
        if sys.stdin.isatty():
            print(f"MCaml REPL ({'Minecraft ' + server.version if server else 'sim'}"
                  " backend). :help for commands.")
        repl.loop(sys.stdin)
    finally:
        try:
            if server:
                server.close()
        finally:
            repl.close()
    return 0


if __name__ == "__main__":
    sys.exit(main())
