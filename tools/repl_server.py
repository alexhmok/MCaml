"""Live-server backend of tools/repl.py (`--server`, PRODUCTION_PLAN 6e).

Runs a compiled REPL input on a real headless vanilla server over RCON,
through verify/server/mcserver.py (the test server verify/diff_server.py
uses: its own flat world in verify/.mcserver/<version>, never a user's
save). Each run:

  1. installs the build and /reloads; a file vanilla refuses to parse is
     an error (vanilla would silently drop the whole function);
  2. gives it sim.World()'s fresh state: no scores but $c256, empty
     storage, no entities, then `__globals_init`. Blocks, game rules and
     other objectives a `cmd!` changed stay changed;
  3. calls the entry with the world frozen, then steps it one game tick
     at a time (`tick step`) while $busy is 1 (a paused run: $ret is final
     once it is not) or a function the program scheduled itself is still
     due, up to max_ticks / max_seconds;
  4. reads `say` lines and a chain-limit overrun back from the server log.
     `tellraw` goes to players only and leaves no trace on a server.

Vanilla has no command that lists scheduled functions, only `schedule
clear`, which tells whether there was one. So a `schedule` that is not the
compiler's own resume (a cmd!, or a MCAML_YIELD_UNWIND=0 build's yields) is
looked for by clearing it after each tick and scheduling it again for the
rest of its delay (the shortest one written for that function).

An already running test server is used as it is and left running (with
the REPL's functions installed); one started here is stopped by close().
"""
from __future__ import annotations

import os
import re
import sys
import time

REPO = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
sys.path.insert(0, os.path.join(REPO, "verify", "server"))
import mcserver  # noqa: E402

UNLIMITED = 2147483647
# Chat in the server log: "[Not Secure] [Rcon] text", "[Not Secure]
# [Server] text" from a scheduled function, "[@] text" on some versions.
_CHAT = re.compile(r"\]: (?:\[Not Secure\] )?\[[^\]]+\] (.*)$")
_BAD_FILE = re.compile(r"Failed to load function (\S+)")
_WHY = re.compile(r"Whilst parsing command on line (\d+): (.*)$")
_SCHEDULE = re.compile(
    r"schedule function (#?[a-z0-9_.-]+:[a-z0-9_./-]+) ([\d.]+)([tsd]?)")
_RESUME = ("mcaml:__resume", "mcaml:rt/__resume")
_LIMIT = "Command execution stopped due to limit"


def load_build(outdir: str) -> dict[str, str]:
    """Function name (a path in a nested build) -> file text."""
    files = {}
    for root, _, names in os.walk(outdir):
        for n in names:
            if n.endswith(".mcfunction"):
                p = os.path.join(root, n)
                name = os.path.relpath(p, outdir)[:-len(".mcfunction")]
                with open(p) as f:
                    files[name.replace(os.sep, "/")] = f.read()
    return files


def top_keys(snbt: str) -> list[str]:
    """Top-level keys, as written, of an SNBT compound `{a: …, "b c": …}`."""
    keys, depth, quote, start, i = [], 0, "", None, 0
    while i < len(snbt):
        c = snbt[i]
        if quote:
            if c == "\\":
                i += 1
            elif c == quote:
                quote = ""
        elif c in "\"'":
            quote = c
            if depth == 1 and start is None:
                start = i
        elif c in "{[":
            depth += 1
        elif c in "]}":
            depth -= 1
        elif depth == 1 and c == ":" and start is not None and start >= 0:
            keys.append(snbt[start:i].strip())
            start = -1                      # in the value, until a comma
        elif depth == 1 and c == ",":
            start = None
        elif depth == 1 and start is None and not c.isspace():
            start = i
        i += 1
    return keys


def snbt_string(out: str) -> str | None:
    """The string in the answer to `data get storage … PATH`."""
    m = re.search(r"""contents: ("(?:[^"\\]|\\.)*"|'(?:[^'\\]|\\.)*')$""",
                  out, re.S)
    if m is None:
        return None
    named = {"n": "\n", "t": "\t", "r": "\r", "b": "\b", "f": "\f", "s": " "}
    return re.sub(
        r"\\(?:u([0-9a-fA-F]{4})|x([0-9a-fA-F]{2})|(.))",
        lambda e: (chr(int(e[1] or e[2], 16)) if e[1] or e[2]
                   else named.get(e[3], e[3])), m[1][1:-1], flags=re.S)


class ServerBackend:
    name = "server"

    def __init__(self, version: str | None, chain_limit: int,
                 max_ticks: int, max_seconds: float, server=None):
        self.version = version or mcserver.VERSION
        self.chain_limit = chain_limit if chain_limit > 0 else UNLIMITED
        self.max_ticks = max_ticks
        self.max_seconds = max_seconds
        self.s = server             # tests pass a fake one
        self.owned = False
        self.told_tellraw = False

    # -- lifecycle -----------------------------------------------------
    def start(self) -> str | None:
        """Start (or attach to) the server. An error message on failure."""
        s = mcserver.Server(self.version)
        running = s._pid() is not None
        if not running:
            why = mcserver.unavailable(self.version)
            if why:
                return why
        self.s, self.owned = s, not running
        print(f"repl: {'using the running' if running else 'starting a'} "
              f"Minecraft {self.version} test server …", file=sys.stderr,
              flush=True)
        try:
            s.start()
            s.cmd("tick freeze")
            # Summoned entities stay loaded near the origin.
            s.cmd("forceload add -16 -16 15 15")
        except (OSError, RuntimeError) as e:
            self.close()
            lines = [l for l in str(e).splitlines()
                     if l.strip() and not l.startswith("WARNING")]
            return (f"the Minecraft {self.version} server did not start: "
                    + "\n  ".join(lines[:1] + lines[1:][-8:]))
        except BaseException:           # Ctrl-C while it boots
            self.close()
            raise
        return None

    def close(self) -> None:
        s, self.s = self.s, None
        if s is None:
            return
        if self.owned:
            s.stop()
        elif s.rcon is not None:
            try:
                self.gamerule(s, UNLIMITED)     # mcserver's setting
            except OSError:
                pass
            s.rcon.close()

    # -- helpers -------------------------------------------------------
    @staticmethod
    def gamerule(s, n: int) -> None:
        s.cmd(f"gamerule max_command_sequence_length {n}")

    def score(self, name: str) -> int | None:
        m = re.search(r" has (-?\d+) \[",
                      self.s.cmd(f"scoreboard players get {name} vars"))
        return int(m.group(1)) if m else None

    def gametime(self) -> int:
        return int(re.search(r"(-?\d+)",
                             self.s.cmd("time query gametime")).group(1))

    def step(self, deadline: float) -> None:
        """Let exactly one game tick run."""
        t = self.gametime()
        self.s.cmd("tick step 1")
        while self.gametime() == t:
            if time.time() > deadline + 10:
                raise RuntimeError("the server stopped ticking")
            time.sleep(0.002)

    def still_due(self, delays: dict[str, int], due: dict[str, int]) -> bool:
        """Update [due] (function -> game time it fires at, oldest first)
        with what is scheduled now among [delays]' functions."""
        now = self.gametime()
        for t in list(due) + [t for t in delays if t not in due]:
            if "Removed" not in self.s.cmd(f"schedule clear {t}"):
                due.pop(t, None)
                continue
            if due.get(t, now) <= now:      # new since the last look
                due.pop(t, None)
                due[t] = now + delays[t]
            self.s.cmd(f"schedule function {t} {due[t] - now}t")
        return bool(due)

    def fresh_state(self, files: dict[str, str]) -> None:
        s = self.s
        s.cmd("scoreboard players reset * vars")
        s.cmd("scoreboard players set $c256 vars 256")
        s.cmd("kill @e[type=!player]")
        roots = {("mcaml:sched", "R"), ("mcaml:sched", "U")}
        for text in files.values():
            roots |= set(re.findall(
                r"storage ([a-z0-9_.-]+:[a-z0-9_./-]+) ([A-Za-z_]\w*)", text))
        for sid, key in sorted(roots):
            s.cmd(f"data remove storage {sid} {key}")
        # Whatever an earlier program left under the same storage ids.
        ids = {sid for sid, _ in roots} | {
            f"mcaml:{n}" for n in ("heap", "stk", "tmp", "objpool",
                                   "region_tmp")}
        for sid in sorted(ids):
            out = s.cmd(f"data get storage {sid}")
            for key in top_keys(out[out.find("{"):] if "{" in out else ""):
                s.cmd(f"data remove storage {sid} {key}")

    def read_log(self, off: int, tag: str) -> str:
        """The server log from [off] up to the chat line [tag]."""
        self.s.cmd(f"say {tag}")
        path = os.path.join(self.s.dir, "stdout.log")
        for _ in range(1000):
            with open(path, encoding="utf-8", errors="replace") as f:
                f.seek(off)
                text = f.read()
            if tag in text:         # up to the start of the tag's line
                return text[:text.rfind("\n", 0, text.index(tag)) + 1]
            time.sleep(0.01)
        raise RuntimeError("the server log does not advance")

    def log_size(self) -> int:
        return os.path.getsize(os.path.join(self.s.dir, "stdout.log"))

    # -- one evaluation --------------------------------------------------
    def run(self, outdir: str, entry: str,
            text_at: str | None = None) -> dict:
        """Same result keys as repl.run_sim, plus `error` and `notes`."""
        if self.s is None:                  # lost in an earlier input
            why = self.start()
            if why:
                return {"error": why}
        try:
            return self._run(load_build(outdir), entry, text_at)
        except (OSError, RuntimeError, ValueError) as e:
            self.close()
            return {"error": f"lost the Minecraft server ({e}); the next "
                             "evaluation reconnects"}

    def _run(self, files: dict[str, str], entry: str,
             text_at: str | None) -> dict:
        s = self.s
        mark = f"__repl_{time.time_ns()}"
        off = self.log_size()
        s.install_functions(files)
        bad = self.rejected(self.read_log(off, mark + "_loaded"), files)
        if bad:
            return {"error": "Minecraft " + self.version + " rejects " +
                             "; ".join(bad)}
        # `schedule` targets other than the compiler's resume, with the
        # shortest delay written for each.
        delays: dict[str, int] = {}
        for text in files.values():
            for t, n, unit in _SCHEDULE.findall(text):
                if t not in _RESUME:
                    d = max(1, round(float(n) * {"s": 20, "d": 24000}.get(unit, 1)))
                    delays[t] = min(d, delays.get(t, d))
        self.fresh_state(files)
        self.gamerule(s, self.chain_limit)
        off = self.log_size()
        if "__globals_init" in files:
            s.cmd("function mcaml:__globals_init")
        deadline = time.time() + self.max_seconds
        # It pauses too if it is larger than a tick's budget.
        while self.score("$busy") == 1 and time.time() < deadline:
            self.step(deadline)
        s.cmd("scoreboard players set $ret vars 0")   # a failed assertion unsets it
        s.cmd(f"say {mark}_begin")
        s.cmd(f"function mcaml:{entry}")
        ticks, pending = 0, None
        due: dict[str, int] = {}
        # (Both are looked at every time: a paused run may also have
        # scheduled something.)
        while (self.still_due(delays, due), self.score("$busy") == 1) \
                != (False, False):
            if ticks >= self.max_ticks:
                pending = f"{self.max_ticks} ticks (--max-ticks)"
            elif time.time() > deadline:
                pending = f"{self.max_seconds:g} seconds (--max-seconds)"
            if pending:
                break
            self.step(deadline)
            ticks += 1
        ret = self.score("$ret")
        # Nothing may fire into the next input's world.
        for t in [*delays, *_RESUME]:
            s.cmd(f"schedule clear {t}")
        text = self.read_log(off, mark + "_end")
        res: dict = {"ret": ret or 0, "ticks": ticks, "notes": []}
        if _LIMIT in text:
            res["abort"] = {"limit": self.chain_limit, "at": None}
        elif pending:
            res["pending"] = pending
        elif ret is None:
            res["stopped"] = True
        if text_at and ret is not None:
            res["text"] = snbt_string(
                s.cmd("data get storage " + text_at % ret).strip())
        body = text[text.index(mark + "_begin"):].splitlines()[1:]
        res["log"] = [("say", m.group(1)) for line in body
                      if (m := _CHAT.search(line))]
        if not self.told_tellraw and any(
                re.search(r"\btellraw ", t) for n, t in files.items()
                if n not in ("__busy", "rt/__busy")):
            self.told_tellraw = True
            res["notes"].append("tellraw output goes to players only; this "
                                "backend cannot show it (say is shown)")
        return res

    @staticmethod
    def rejected(log: str, files: dict[str, str]) -> list[str]:
        """One message per function file vanilla could not load."""
        out = []
        for chunk in re.split(r"(?=Failed to load function )", log)[1:]:
            name = _BAD_FILE.match(chunk).group(1)
            why = next((m for line in chunk.splitlines()
                        if (m := _WHY.search(line))), None)
            if why is None:
                out.append(name)
                continue
            src = files.get(name.partition(":")[2], "").splitlines()
            n = int(why.group(1))
            cmd = f" `{src[n - 1]}`" if 0 < n <= len(src) else ""
            out.append(f"{name}, line {n}{cmd}: {why.group(2)}")
        return out
