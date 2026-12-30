#!/usr/bin/env python3
"""Scripted test for sim/debug.py (6b) and debuginfo.json (6a).

Compiles test programs with MCAML_DEBUG_INFO=1, drives the debugger
non-interactively through stdin, and checks that the expected lines
appear in the transcript in order. Run from anywhere:

    python3 tools/test_debugger.py

Exit 0 iff every scenario passes. Also run by tools/verify_canary.py.
"""
import json
import os
import re
import shutil
import subprocess
import sys
import tempfile

REPO = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
sys.path.insert(0, os.path.join(REPO, "sim"))
import layout  # noqa: E402  (flat names in either file layout)
MCAML = os.path.join(REPO, "mcaml")
DEBUG = os.path.join(REPO, "sim", "debug.py")
TEST_ALL = "scripts/tests/test_all.mcaml"
NESTED_REF = "scripts/tests/test_nested_ref.mcaml"
CALL_WINDOWS = "scripts/tests/test_call_windows.mcaml"


def compile_(src, outdir, **env):
    e = dict(os.environ, MCAML_DEBUG_INFO="1", **env)
    r = subprocess.run([MCAML, src, "-o", outdir], cwd=REPO, env=e,
                       capture_output=True)
    if r.returncode != 0:
        raise SystemExit(f"compile failed: {src}\n{r.stderr.decode()}")


def drive(outdir, args, cmds):
    r = subprocess.run([sys.executable, DEBUG, outdir] + args,
                       input="\n".join(cmds) + "\n", capture_output=True,
                       text=True, timeout=120)
    return r.stdout + r.stderr


def expect_in_order(label, out, wants):
    pos = 0
    for w in wants:
        i = out.find(w, pos)
        if i < 0:
            print(f"FAIL {label}: missing (in order) {w!r}\n"
                  f"--- transcript ---\n{out}")
            return False
        pos = i + len(w)
    return True


def main() -> int:
    work = tempfile.mkdtemp(prefix="mcaml_dbg_")
    ok = True
    try:
        ta = os.path.join(work, "ta")
        compile_(TEST_ALL, ta)

        # 6a: the variable map names driver's locals and fib's parameter.
        info = json.load(open(os.path.join(ta, "debuginfo.json")))
        names = {e["name"] for es in info["functions"]["driver"]["slots"]
                 .values() for e in es}
        if not {"seed", "s", "f"} <= names:
            print(f"FAIL debuginfo.json: driver names {sorted(names)}")
            ok = False

        # Marker tidying: every `#` marker is followed by a command it
        # covers (no marker-marker pairs, no trailing marker) and never
        # restates the line already in force in its file. An arm dispatch
        # (MCAML_OUTLINE_ARMS) runs another file's lines in the same
        # frame, so it clears the line in force, as Debuginfo.tidy_markers
        # does.
        # Both layouts: every file, nested folders included, and an arm
        # target recognised by its flat name (`f/arm3` is `f__arm3`).
        dispatch = re.compile(r'function mcaml:(\S+)$')
        for rel in layout.files(ta).values():
            n = rel + ".mcfunction"
            lines = open(os.path.join(ta, n)).read().splitlines()
            in_force = None
            for i, l in enumerate(lines):
                if not l.startswith("# "):
                    m = dispatch.search(l)
                    if m and re.search(r'__arm\d+$', layout.unnest(m.group(1))):
                        in_force = None
                    continue
                nxt = lines[i + 1] if i + 1 < len(lines) else None
                if nxt is None or nxt.startswith("#") or l == in_force:
                    print(f"FAIL marker tidy: {n}:{i + 1} {l!r}")
                    ok = False
                in_force = l

        # Breakpoint, locals, step into a call, backtrace, finish, next.
        out = drive(ta, ["driver", "5"], [
            "break test_all.mcaml:47", "run", "info locals", "print s",
            "step", "step", "bt", "print n", "finish", "next", "quit"])
        ok &= expect_in_order("break/step/finish", out, [
            "Breakpoint 1, driver at test_all.mcaml:47",
            "s = 15  ($r", "seed = 5  ($r",
            "(mdb) print s", "s = 15",
            "fib at test_all.mcaml:32", "fib at test_all.mcaml:35",
            "#0  fib at test_all.mcaml:35", "#1  driver at test_all.mcaml:47",
            "n = 5",
            "Run till exit from #0  fib", "Value returned: $ret = 5",
            "driver at test_all.mcaml:48",
            "[program killed]"])

        # Non-tail recursion: caller frames read slots saved on the stack.
        out = drive(ta, ["driver", "5"], [
            "break 35", "run", "c", "c", "bt", "print n", "up", "print n",
            "up", "print n", "print nosuch", "delete", "c"])
        ok &= expect_in_order("recursion frames", out, [
            "#0  fib at test_all.mcaml:35", "#1  fib", "#2  fib",
            "#3  driver at test_all.mcaml:47",
            "n = 3", "#1  fib", "n = 4", "#2  fib", "n = 5",
            'No symbol "nosuch" in fib.',
            "[say] all checks passed",
            "[program exited] driver returned $ret = 1"])

        # Branch attribution: fib's base case (`n` on line 33 has no
        # marker of its own) is laid out after line 35's code. Without the
        # marker cfg_build restates at each branch arm it inherited line
        # 35, so `break 35` also stopped in every base case (16 hits for
        # fib 5 instead of the 7 calls with n >= 2).
        out = drive(ta, ["fib", "5"], ["break 35", "run"] + ["c"] * 20)
        hits = out.count("Breakpoint 1, fib at test_all.mcaml:35")
        if hits != 7:
            print(f"FAIL branch attribution: break 35 hit {hits} times "
                  f"for fib 5 (want 7)\n--- transcript ---\n{out}")
            ok = False
        ok &= expect_in_order("branch attribution", out, [
            "[program exited] fib returned $ret = 5"])
        out = drive(ta, ["fib", "1"], ["start", "step", "print n", "step"])
        ok &= expect_in_order("base-case step", out, [
            "fib at test_all.mcaml:32", "(mdb) step",
            "fib at test_all.mcaml:32", "n = 1",
            "[program exited] fib returned $ret = 1"])

        # Tail recursion is a loop: frames don't pile up; function break.
        out = drive(ta, ["driver", "5"], [
            "break sum_to", "run", "next", "next", "next", "bt",
            "info locals", "quit"])
        ok &= expect_in_order("tail loop", out, [
            "Breakpoint 1, sum_to at test_all.mcaml:39",
            "sum_to at test_all.mcaml:42", "sum_to at test_all.mcaml:39",
            "sum_to at test_all.mcaml:42",
            "#0  sum_to at test_all.mcaml:42\n#1  driver at test_all.mcaml:46\n(mdb)",
            "acc = 5", "n = 4"])

        # Lines without a marker are flagged; stepi shows raw commands.
        # `start` stops on the first command after driver's line-46
        # marker; stepi runs it and shows the next physical command. Read
        # that command from the build rather than pinning one build's code
        # (MCAML_O0 emits an extra copy there; MCAML_NESTED_FILES moves the
        # call helper to driver/call1).
        with open(os.path.join(ta, layout.files(ta)["driver"] + ".mcfunction")) as f:
            drv = f.read().splitlines()
        at46 = next(i for i, l in enumerate(drv)
                    if l.startswith("# ") and l.endswith("test_all.mcaml:46"))
        after46 = [l for l in drv[at46 + 1:] if not l.startswith("#")]
        out = drive(ta, ["driver", "5"], [
            "break 33", "start", "stepi", "quit"])
        ok &= expect_in_order("no-marker/start/stepi", out, [
            "Note: no code is marked for line 33",
            "driver at test_all.mcaml:46",
            "driver: " + after46[1]])

        # Location-only: no debuginfo, breakpoints and raw scores still work.
        out = drive(ta, ["driver", "5", "--no-debuginfo"], [
            "break test_all.mcaml:35", "run", "bt", "print n",
            "print $r0", "quit"])
        ok &= expect_in_order("location-only", out, [
            "location-only debugging",
            "Breakpoint 1, fib at test_all.mcaml:35",
            "#1  driver at test_all.mcaml:47",
            "No debuginfo.json", "$r0 = 5"])

        # Pauses are resumed as scheduled ticks.
        tk = os.path.join(work, "tk")
        compile_(TEST_ALL, tk, MCAML_LOOP_ITER_LIMIT="2")
        out = drive(tk, ["sum_to", "4", "0"], [
            "break 42", "run", "c", "print n", "delete", "c"])
        # Resumes go through the dispatcher, and the global budget
        # decides which iteration pauses (the first chain refills
        # once), so only pin the stops, a resume and the result.
        ok &= expect_in_order("ticks", out, [
            "Breakpoint 1, sum_to", "Breakpoint 1, sum_to", "n = 3",
            "scheduled mcaml:", "__resume",   # rt/__resume when nested
            "[program exited] sum_to returned $ret = 10"])

        # Reverse execution (deterministic replay). From line 47, rsi
        # lands on line 46's last command (driver's copy of sum_to's
        # result), read from the build: its slot depends on the calling
        # convention (MCAML_NO_CALL_WINDOWS=1 vs slot windows).
        # Under the scheduler driver's lines after its first call
        # to a loop live in its segments (driver__s<N>), in chain order.
        files_ta = layout.files(ta)
        logical = list(drv)
        for flat in sorted((f for f in files_ta if re.fullmatch(r"driver__s\d+", f)),
                           key=lambda f: int(f.rsplit("s", 1)[1])):
            with open(os.path.join(ta, files_ta[flat] + ".mcfunction")) as f:
                logical += f.read().splitlines()
        at47 = next(i for i, l in enumerate(logical)
                    if l.startswith("# ") and l.endswith("test_all.mcaml:47"))
        ret_copy = [l for l in logical[:at47] if not l.startswith("#")
                    and not l.startswith("return run function mcaml:driver")][-1]
        out = drive(ta, ["driver", "5"], [
            "break 35", "run", "c", "print n", "rc", "bt", "print n",
            "rs", "rs", "rsi", "rn", "rn", "c", "print n", "quit"])
        # stepi names the physical file. Under the scheduler the
        # lines after driver's call to a loop live in its segment
        # (driver__s0, or driver/s0 when nested): same frame, other file.
        rsi_line = "driver: " + ret_copy
        m = re.search(r"\(mdb\) rsi\n(driver(?:__s|/s)\d+): ", out)
        rsi_line = rsi_line.replace("driver", m.group(1) if m else "driver__s?", 1)
        ok &= expect_in_order("reverse step/next/continue/stepi", out, [
            "(mdb) print n", "n = 4",
            "(mdb) rc", "Breakpoint 1, fib at test_all.mcaml:35",
            "#0  fib at test_all.mcaml:35\n#1  driver at test_all.mcaml:47\n",
            "n = 5",
            "(mdb) rs", "fib at test_all.mcaml:32",
            "(mdb) rs", "driver at test_all.mcaml:47",
            "(mdb) rsi", rsi_line,
            "(mdb) rn", "driver at test_all.mcaml:46",
            "(mdb) rn", "No more reverse-execution history",
            # Forward again from the replayed position.
            "(mdb) c", "Breakpoint 1, fib at test_all.mcaml:35", "n = 5"])

        out = drive(ta, ["driver", "5"], [
            "break 35", "run", "c", "rf", "bt", "print n", "step",
            "print n", "quit"])
        ok &= expect_in_order("reverse-finish", out, [
            "(mdb) rf", "Run back to call of #0  fib",
            "#0  fib at test_all.mcaml:35\n#1  driver at test_all.mcaml:47\n",
            "n = 5", "(mdb) step", "fib at test_all.mcaml:32", "n = 4"])

        # Replays are silent: output already shown is not repeated.
        out = drive(ta, ["driver", "5"], ["break 49", "run", "rs", "quit"])
        if out.count("[say] classifying") != 1:
            print(f"FAIL reverse replay echoed output:\n{out}")
            ok = False

        # Reverse across scheduled ticks.
        out = drive(tk, ["sum_to", "4", "0"], [
            "break 42", "run", "c", "c", "print n", "rc", "print n", "rc",
            "print n", "quit"])
        ok &= expect_in_order("reverse across ticks", out, [
            "n = 2", "(mdb) rc", "Breakpoint 1, sum_to", "n = 3",
            "(mdb) rc", "Breakpoint 1, sum_to", "n = 4"])

        # Refs print by source name from their reserved scores. !s is
        # read at the third stop: the optimized build (P2 inlining +
        # Ref_fold) folds the unrolled inner loop, so s's score is only
        # written where its final value is needed.
        nr = os.path.join(work, "nr")
        compile_(NESTED_REF, nr)
        out = drive(nr, ["nested_sum"], [
            "break test_nested_ref.mcaml:20", "run", "print !r", "c",
            "print !r", "c", "print !s", "print !r", "delete", "c"])
        ok &= expect_in_order("refs", out, [
            "!r = 0", "!r = 3", "!s = 3", "!r = 6",
            "[program exited] nested_sum returned $ret = 9"])

        # A ref on the heap prints from its cell.
        hr = os.path.join(work, "heap_ref.mcaml")
        with open(hr, "w") as f:
            f.write("let rec bump r n =\n  if n = 0 then 0\n"
                    "  else (r := !r + n;\n    bump r (n - 1))\n"
                    "let main (n : int) =\n  let count = ref 5 in\n"
                    "  let k = bump count n in\n  !count + k\n")
        compile_(hr, os.path.join(work, "hr"))
        out = drive(os.path.join(work, "hr"), ["main", "3"], [
            "break heap_ref.mcaml:4", "run", "print !r", "c", "print !r",
            "delete", "c"])
        ok &= expect_in_order("heap refs", out, [
            "!r = 8  (heap cell 0)", "!r = 10  (heap cell 0)",
            "[program exited] main returned $ret = 11"])

        # 3b slot windows: a guarded non-recursive call goes through a
        # frameless _callN helper (no mcaml:stk frame). The caller's
        # variables keep their live scores (not "<not preserved>"), and
        # frames further out still index mcaml:stk correctly although
        # the frameless helpers in between pushed nothing. Only variables
        # live across the call are pinned (dead ones legitimately print
        # <not preserved across call> where a frame helper skipped them).
        cw = os.path.join(work, "cw")
        compile_(CALL_WINDOWS, cw)
        out = drive(cw, ["guarded_test"], [
            "break countup", "run", "up", "info locals", "quit"])
        ok &= expect_in_order("frameless helper caller", out, [
            "#1  guarded at test_call_windows.mcaml:", "k = 28"])
        out = drive(cw, ["walk_test"], [
            "break mix", "run", "c", "c", "up", "info locals", "up",
            "info locals", "up", "info locals", "quit"])
        ok &= expect_in_order("frames across frameless helpers", out, [
            "#1  walk", "n = 18",
            "#2  walk", "m = 46", "#3  walk", "m = 39"])

        # A non-tail closure call: under the scheduler it goes through a
        # `__w<N>` file, which must not hide the caller's frame.
        cl = os.path.join(work, "cl")
        src = os.path.join(work, "ntc.mcaml")
        with open(src, "w") as fh:
            fh.write("""\
let rec ntc (n : int) (acc : int) (flag : bool) : int =
  if n <= 0 then
    acc + 0
  else
    let next = if n % 2 = 0 then (fun (m : int) -> ntc m (acc + n) false)
               else (fun (m : int) -> ntc m (acc - 1) true) in
    let z = if flag then next (n - 1) + n else 4 in
    if flag then z * 2 else z
""")
        compile_(src, cl)
        out = drive(cl, ["ntc", "1", "0", "1"], [
            "break ntc.mcaml:3", "run", "bt", "up", "info locals", "c"])
        ok &= expect_in_order("caller of a closure", out, [
            "#1  ntc at ntc.mcaml:7", "n = 1", "ntc returned $ret = 0"])
        # Strings and chars print as text, not as their numbers.
        st = os.path.join(work, "st")
        src = os.path.join(work, "text.mcaml")
        with open(src, "w") as fh:
            fh.write("""\
let rec shout (n : int) (name : string) (c : char) : string =
  let line = "hi \\"" ^ name ^ "\\"" in
  let kept = ref "" in
  print_endline line;
  kept := line ^ String.make n c;
  if n = 0 then !kept
  else shout (n - 1) !kept c

let go (n : int) : int = String.length (shout n "bo" '!')
""")
        compile_(src, st)
        out = drive(st, ["go", "1"], [
            "break text.mcaml:4", "run", "info locals", "next", "next",
            "print !kept", "delete", "c"])
        ok &= expect_in_order("strings", out, [
            "c = '!'", 'line = "hi \\"bo\\""', '[chat] hi "bo"',
            '!kept = "hi \\"bo\\"!"', '[chat] hi "hi "bo"!"',
            "[program exited] go returned $ret = 13"])
    finally:
        shutil.rmtree(work, ignore_errors=True)
    print("PASS debugger scripted sessions" if ok else "FAIL debugger")
    return 0 if ok else 1


if __name__ == "__main__":
    sys.exit(main())
