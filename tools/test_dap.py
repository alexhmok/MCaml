#!/usr/bin/env python3
"""Scripted DAP sessions against sim/dap.py (PRODUCTION_PLAN 6c).

Starts the adapter as a subprocess, speaks Content-Length framed DAP to
it the way VS Code does, and checks responses and events. Run from
anywhere:

    python3 tools/test_dap.py

Exit 0 iff every scenario passes. Also run by tools/verify_canary.py.
"""
import json
import os
import queue
import shutil
import subprocess
import sys
import tempfile
import threading

REPO = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
MCAML = os.path.join(REPO, "mcaml")
DAP = os.path.join(REPO, "sim", "dap.py")
TEST_ALL = os.path.join(REPO, "scripts", "tests", "test_all.mcaml")
TIMEOUT = 60


class Fail(Exception):
    pass


class Client:
    def __init__(self):
        self.p = subprocess.Popen([sys.executable, DAP], stdin=subprocess.PIPE,
                                  stdout=subprocess.PIPE,
                                  stderr=subprocess.PIPE)
        self.seq = 1
        self.q = queue.Queue()
        self.events = []        # every event seen, in order
        self.seen = 0
        self.closed = False
        threading.Thread(target=self._reader, daemon=True).start()

    def _reader(self):
        rd = self.p.stdout
        while True:
            length = None
            while True:
                line = rd.readline()
                if not line:
                    self.q.put(None)
                    return
                line = line.strip()
                if not line:
                    break
                k, _, v = line.decode().partition(":")
                if k.lower() != "content-length":
                    self.q.put(("garbage", line))
                    return
                length = int(v)
            if length is None:
                self.q.put(("garbage", b"missing Content-Length"))
                return
            self.q.put(json.loads(rd.read(length)))

    def _next(self):
        try:
            m = self.q.get(timeout=TIMEOUT)
        except queue.Empty:
            raise Fail("timed out waiting for the adapter")
        if m is None:
            raise Fail("adapter closed its output; stderr:\n"
                       + self.p.stderr.read().decode())
        if isinstance(m, tuple):
            raise Fail(f"non-DAP bytes on stdout: {m[1]!r}")
        if m.get("type") == "event":
            self.events.append(m)
        return m

    def request(self, command, ok=True, **args):
        s = self.seq
        self.seq += 1
        data = json.dumps({"seq": s, "type": "request", "command": command,
                           "arguments": args}).encode()
        self.p.stdin.write(b"Content-Length: %d\r\n\r\n" % len(data) + data)
        self.p.stdin.flush()
        while True:
            m = self._next()
            if m.get("type") == "response" and m["request_seq"] == s:
                if m["success"] != ok:
                    raise Fail(f"{command}: success={m['success']} "
                               f"(want {ok}): {m.get('message')}")
                if m["command"] != command:
                    raise Fail(f"{command}: response names {m['command']}")
                return m.get("body") or {}

    def wait_event(self, name):
        """Next [name] event after the last one waited for (events that
        arrived while waiting for responses count, in order)."""
        while True:
            for i in range(self.seen, len(self.events)):
                if self.events[i]["event"] == name:
                    self.seen = i + 1
                    return self.events[i]
                if self.events[i]["event"] == "terminated":
                    raise Fail(f"program ended while waiting for {name!r}; "
                               f"output:\n{self.output()}")
            self.seen = len(self.events)
            self._next()

    def output(self):
        return "".join(e["body"]["output"] for e in self.events
                       if e["event"] == "output")

    def close(self):
        if self.closed:
            return
        self.closed = True
        try:
            self.p.stdin.close()
        except OSError:
            pass
        try:
            self.p.wait(timeout=10)
        except subprocess.TimeoutExpired:
            self.p.kill()
            raise Fail("adapter did not exit after its input closed")
        # Everything it wrote, up to EOF, must have been DAP frames.
        while True:
            try:
                m = self.q.get(timeout=TIMEOUT)
            except queue.Empty:
                raise Fail("adapter output never reached EOF")
            if m is None:
                return
            if isinstance(m, tuple):
                raise Fail(f"non-DAP bytes on stdout: {m[1]!r}")


def check(cond, msg):
    if not cond:
        raise Fail(msg)


def start(c, **launch):
    caps = c.request("initialize", adapterID="mcaml", linesStartAt1=True)
    check(caps.get("supportsStepBack") and
          caps.get("supportsConfigurationDoneRequest"),
          f"initialize capabilities: {caps}")
    c.request("launch", **launch)
    c.wait_event("initialized")


def stopped(c, reason):
    e = c.wait_event("stopped")
    check(e["body"]["reason"] == reason,
          f"stopped reason {e['body']['reason']!r}, want {reason!r}: {e}")
    return e["body"]


def top(c, n=None):
    """[(name, basename, line)] of the stack, innermost first."""
    fs = c.request("threads")["threads"]
    check([t["id"] for t in fs] == [1], f"threads: {fs}")
    st = c.request("stackTrace", threadId=1)["stackFrames"]
    return [(f["name"], os.path.basename(f.get("source", {}).get("path", "")),
             f["line"]) for f in st], st


def local(c, fid, name):
    sc = c.request("scopes", frameId=fid)["scopes"]
    loc = next(s for s in sc if s["name"] == "Locals")
    vs = c.request("variables",
                   variablesReference=loc["variablesReference"])["variables"]
    return {v["name"]: v["value"] for v in vs}.get(name)


def scenario_breakpoints(work):
    """Line breakpoints, stack, locals, evaluate, continue, reverse,
    step in / out / over, exit."""
    out = os.path.join(work, "ta")
    r = subprocess.run([MCAML, TEST_ALL, "-o", out], cwd=REPO,
                       env=dict(os.environ, MCAML_DEBUG_INFO="1"),
                       capture_output=True)
    check(r.returncode == 0, f"compile failed: {r.stderr.decode()}")
    c = Client()
    try:
        start(c, outDir=out, function="driver", args=[5])
        bps = c.request("setBreakpoints", source={"path": TEST_ALL},
                        breakpoints=[{"line": 35}, {"line": 33}])["breakpoints"]
        check([b["verified"] for b in bps] == [True, False],
              f"breakpoint verification (35 marked, 33 not): {bps}")
        c.request("configurationDone")
        b = stopped(c, "breakpoint")
        check(b["hitBreakpointIds"] == [bps[0]["id"]], f"hit ids: {b}")
        frames, st = top(c)
        check(frames == [("fib", "test_all.mcaml", 35),
                         ("driver", "test_all.mcaml", 47)],
              f"stack at first hit: {frames}")
        check(os.path.realpath(st[0]["source"]["path"]) ==
              os.path.realpath(TEST_ALL), f"source path: {st[0]}")
        check(local(c, 1, "n") == "5", "locals: fib n should be 5")
        check(local(c, 2, "seed") == "5", "locals: driver seed should be 5")
        ev = c.request("evaluate", expression="n", frameId=1, context="hover")
        check(ev["result"] == "5", f"evaluate n: {ev}")
        c.request("evaluate", ok=False, expression="nosuch", frameId=1)
        sc = c.request("scopes", frameId=1)["scopes"]
        reg = next(s for s in sc if s["name"] == "Scores")
        vs = c.request("variables",
                       variablesReference=reg["variablesReference"])
        check(any(v["name"] == "param_0" for v in vs["variables"]),
              f"Scores scope lacks param_0: {vs}")

        c.request("continue", threadId=1)
        stopped(c, "breakpoint")
        check(c.request("evaluate", expression="n", frameId=1)["result"]
              == "4", "second hit: n should be 4")
        frames, _ = top(c)
        check(len(frames) == 3, f"recursion: 3 frames expected: {frames}")

        # Reverse: back to the first hit, then step back into the caller.
        c.request("reverseContinue", threadId=1)
        stopped(c, "breakpoint")
        check(c.request("evaluate", expression="n", frameId=1)["result"]
              == "5", "reverseContinue: n should be 5 again")
        c.request("stepBack", threadId=1)
        stopped(c, "step")
        frames, _ = top(c)
        check(frames[0] == ("fib", "test_all.mcaml", 32),
              f"stepBack: {frames}")
        c.request("stepBack", threadId=1)
        stopped(c, "step")
        frames, _ = top(c)
        check(frames == [("driver", "test_all.mcaml", 47)],
              f"stepBack into caller: {frames}")

        # Forward from the replayed position: in, out, over.
        c.request("setBreakpoints", source={"path": TEST_ALL}, breakpoints=[])
        c.request("stepIn", threadId=1)
        stopped(c, "step")
        frames, _ = top(c)
        check(frames[0] == ("fib", "test_all.mcaml", 32), f"stepIn: {frames}")
        c.request("stepOut", threadId=1)
        stopped(c, "step")
        check("Value returned: $ret = 5" in c.output(),
              f"stepOut output:\n{c.output()}")
        frames, _ = top(c)
        check(frames == [("driver", "test_all.mcaml", 47)],
              f"stepOut: {frames}")
        c.request("stepOut", ok=False, threadId=1)
        c.request("next", threadId=1)
        stopped(c, "step")
        frames, _ = top(c)
        check(frames == [("driver", "test_all.mcaml", 48)], f"next: {frames}")

        c.request("continue", threadId=1)
        e = c.wait_event("exited")
        check(e["body"]["exitCode"] == 1, f"exit code: {e}")
        c.wait_event("terminated")
        check("all checks passed" in c.output(), "say output missing")
        check(any(e["body"].get("category") == "stdout"
                  and "all checks passed" in e["body"]["output"]
                  for e in c.events if e["event"] == "output"),
              "say output should be category stdout")
        c.request("disconnect")
    finally:
        c.close()


def scenario_compile_entry(work):
    """`program` compiles first; stopOnEntry; function breakpoint;
    disconnect while stopped."""
    c = Client()
    try:
        start(c, program=TEST_ALL, function="driver", args=[5],
              stopOnEntry=True)
        c.request("configurationDone")
        stopped(c, "entry")
        frames, _ = top(c)
        check(frames == [("driver", "test_all.mcaml", 46)], f"entry: {frames}")
        # Step over line 46's call to sum_to (its lines 39/42 are marked).
        c.request("next", threadId=1)
        stopped(c, "step")
        frames, _ = top(c)
        check(frames == [("driver", "test_all.mcaml", 47)], f"next: {frames}")
        fb = c.request("setFunctionBreakpoints",
                       breakpoints=[{"name": "fib"}, {"name": "nope"}])
        check([b["verified"] for b in fb["breakpoints"]] == [True, False],
              f"function breakpoints: {fb}")
        c.request("continue", threadId=1)
        stopped(c, "function breakpoint")
        frames, _ = top(c)
        check(frames == [("fib", "test_all.mcaml", 32),
                         ("driver", "test_all.mcaml", 47)],
              f"function breakpoint: {frames}")
        c.request("disconnect")
        c.close()
        check(c.p.returncode == 0, f"adapter exit status {c.p.returncode}")
    finally:
        c.close()

    c = Client()
    try:
        c.request("initialize", adapterID="mcaml")
        c.request("launch", ok=False, program=os.path.join(work, "nope.mcaml"),
                  function="driver")
        c.request("launch", ok=False, outDir=work)    # no function
    finally:
        c.close()


def scenario_chain_limit(work):
    """A maxCommandChainLength overrun is a stopped event with a reason."""
    c = Client()
    try:
        start(c, program=TEST_ALL, function="driver", args=[5], chainLimit=50)
        c.request("configurationDone")
        b = stopped(c, "exception")
        check(b.get("description") == "Chain limit reached"
              and "50" in b.get("text", ""), f"chain-limit stop: {b}")
        frames, _ = top(c)
        check(frames and frames[-1][0] == "driver",
              f"chain-limit stack: {frames}")
        c.request("continue", threadId=1)
        c.wait_event("terminated")
        check("rest of the chain dropped" in c.output(),
              f"chain-limit output:\n{c.output()}")
        c.request("disconnect")
    finally:
        c.close()


def main() -> int:
    work = tempfile.mkdtemp(prefix="mcaml_dap_test_")
    ok = True
    try:
        for sc in (scenario_breakpoints, scenario_compile_entry,
                   scenario_chain_limit):
            try:
                sc(work)
            except Fail as e:
                print(f"FAIL {sc.__name__}: {e}")
                ok = False
    finally:
        shutil.rmtree(work, ignore_errors=True)
    print("PASS dap scripted sessions" if ok else "FAIL dap")
    return 0 if ok else 1


if __name__ == "__main__":
    sys.exit(main())
