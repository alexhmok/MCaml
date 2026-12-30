#!/usr/bin/env python3
"""Strings under many builds (run from verify_canary.py).

1. scripts/tests/test_strings.mcaml prints what OCaml prints under every
   build in CONFIGS: no optimization, both layout flags, budgets so small
   that runs pause inside string programs, cuts every few commands.
2. PROGRAMS: what OCaml has no counterpart for (failed positions, flush,
   regions, output at load), with the exact chat and what must be left.

    python3 tools/test_strings.py [--jobs N]
"""
import concurrent.futures
import json
import os
import shutil
import subprocess
import sys
import tempfile

REPO = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
sys.path.insert(0, os.path.join(REPO, "sim"))
import sim  # noqa: E402

TINY = {"MCAML_TICK_COMMANDS": "60"}
CONFIGS = {
    "default": {},
    "O0": {"MCAML_O0": "1"},
    "outline+nested": {"MCAML_OUTLINE_ARMS": "1", "MCAML_NESTED_FILES": "1"},
    "outline O0": {"MCAML_OUTLINE_ARMS": "1", "MCAML_O0": "1"},
    "debug": {"MCAML_DEBUG_INFO": "1"},
    "tiny": TINY,
    "tiny O0": {**TINY, "MCAML_O0": "1"},
    "tiny nested": {**TINY, "MCAML_NESTED_FILES": "1", "MCAML_OUTLINE_ARMS": "1"},
    "cuts 1": {**TINY, "MCAML_TICK_BUDGET": "1"},
    "cuts 4": {**TINY, "MCAML_TICK_BUDGET": "4"},
    "cuts 4 O0": {**TINY, "MCAML_TICK_BUDGET": "4", "MCAML_O0": "1"},
    "mid": {"MCAML_TICK_COMMANDS": "2000"},
    "cuts 40": {"MCAML_TICK_COMMANDS": "400", "MCAML_TICK_BUDGET": "40"},
    "no windows": {"MCAML_NO_CALL_WINDOWS": "1"},
    "no inline2": {"MCAML_NO_INLINE2": "1", "MCAML_NO_CALL_WINDOWS": "1"},
    "legacy": {"MCAML_YIELD_UNWIND": "0"},
}

# (name, source, entry, chat, $ret or None, stops). `stops`: the run ends in
# a failure. With MCAML_YIELD_UNWIND=0 a failure only leaves the function it
# is in, as `assert` does, so there only the first messages are compared.
PROGRAMS = [
    ("flush", """let f () =
  print_string "held "; flush stdout;
  print_string "back"; print_int 1; print_newline ();
  Printf.printf "a%!b%!\\n%!"
""", "f", ["held ", "back1", "a", "b", ""], 0, False),
    ("open line at the end", """let g () = print_string "x"; print_int 5
let f () = g (); print_char '!'
""", "f", ["x5!"], 0, False),
    ("load", """let r () = String.concat "-" ["a"; "b"]
let () = print_endline "hi"
let () = print_string (r ()); print_string (string_of_int 3)
let f () = String.length (r ())
""", "f", [], 3, False),
    ("get", """let at s i = s.[i]
let f () =
  print_string "open ";
  let c = at "abc" 3 in
  print_char c; 7
""", "f", ["open ", "[MCaml] p.mcaml:1: position 3 is outside the string (length 3)"],
     None, True),
    ("get negative", """let at (s : string) i = s.[i]
let f () = Char.code (at ("ab" ^ "c") (-1))
""", "f", ["[MCaml] p.mcaml:1: position -1 is outside the string (length 3)"],
     None, True),
    ("get constant", """let f () =
  let c = ""
    .[0] in
  Char.code c
""", "f", ["[MCaml] p.mcaml:3: position 0 is outside the string (length 0)"],
     None, True),
    ("sub", """let cut s i n = String.sub s i n
let f () = print_endline (cut "hello" 1 3); print_endline (cut "hello" 3 3)
""", "f", ["ell", "[MCaml] p.mcaml:1: String.sub: positions 3 to 6 are not in "
           "the string (length 5)"], None, True),
    ("sub negative", """let cut s i n = String.sub s i n
let f () = print_endline (cut "hello" 5 0); print_endline (cut "hello" 2 (-1))
""", "f", ["", "[MCaml] p.mcaml:1: String.sub: positions 2 to 1 are not in "
           "the string (length 5)"], None, True),
    ("make", """let m n = String.make n 'x'
let f () = print_endline (m 3); print_endline (m (-2))
""", "f", ["xxx", "[MCaml] p.mcaml:1: String.make: bad length -2"], None, True),
    ("chr", """let c n = Char.chr n
let f () = Printf.printf "%c\\n" (c 65); Printf.printf "%c\\n" (c 256)
""", "f", ["A", "[MCaml] p.mcaml:1: Char.chr: 256 is not in 0..255"], None, True),
    ("assert after output", """let check n = assert (n < 2)
let f () = print_string "n = "; print_int 2; check 2; print_endline "no"
""", "f", ["n = 2", "[MCaml] Assertion failed: p.mcaml:1"], None, True),
    ("fail deep", """let rec down s i = if i < 0 then 0 else Char.code s.[i] + down s (i + 1)
let f () = let l = ["a"] in down (String.concat "" l) 0
""", "f", ["[MCaml] p.mcaml:1: position 1 is outside the string (length 1)"],
     None, True),
    ("region", """let build n =
  let rec go i acc = if i = 0 then acc else go (i - 1) (acc ^ string_of_int i) in
  go n ""
let f () =
  let keep = "k" ^ string_of_int 1 in
  let s = region (fun () -> build 12) in
  let t = region (fun () -> let _ = build 3 in keep) in
  let u = region (fun () -> let _ = build 2 in "lit") in
  let c = region (fun () -> (build 4).[1]) in
  let n = region (fun () -> print_string (build 3); String.length (build 10)) in
  Printf.printf " %s %s %s %c %d %s\\n" s t u c n (s ^ keep)
""", "f", ["321 121110987654321 k1 lit 3 11 121110987654321k1"], 0, False),
    ("short circuit", """let at s i c = s.[i] = c
let skip s = let rec go i = if i < String.length s && s.[i] = ' ' then go (i + 1) else i in go 0
let loud b = print_string "?"; b
let all p s =
  let rec go i = i >= String.length s || (p s.[i] && go (i + 1)) in go 0
let f () =
  let s = "  " in
  let b = String.length s > 5 && at s 5 'x' in
  let c = true || loud true in
  let d = loud false && loud true in
  Printf.printf "%d %b %b %b %b\\n" (skip s) b c d (all (fun c -> c = ' ') s)
""", "f", ["?2 false true false true"], 0, False),
    ("other units", """let f () =
  let s = "a\\u{1F600}\\u{20ac}" in
  let c = s.[3] in
  Printf.printf "%d %c%b %s|%s\\n" (String.length s) c (c = s.[3])
    (String.sub s 1 2) (String.make 2 c);
  print_int (Char.code "\\u{e9}".[0]); print_newline ()
""", "f", ["4 \\u20actrue \\U0001f600|\\u20ac\\u20ac".encode().decode("unicode_escape"),
           "233"], 0, False),
    ("heavy", """let rec sum s i acc =
  if i >= String.length s then acc else sum s (i + 1) (acc + Char.code s.[i])
let rec join l = match l with [] -> "" | h :: t -> h ^ join t
let rec make n = if n = 0 then [] else (String.make 3 '"' ^ string_of_int n) :: make (n - 1)
let f () =
  let big = String.make 20000 'x' in
  let s = join (make 20) in
  let t = big ^ "\\\\" ^ big in
  Printf.printf "%d %d %d %b\\n" (String.length t) (String.length s) (sum s 0 0)
    (t = big ^ "\\\\" ^ big && compare t (t ^ "a") < 0)
""", "f", ["40001 91 %d true" % (60 * 34 + sum(
        ord(c) for n in range(1, 21) for c in str(n)))], 0, False),
    ("shadowed", """let print_int n = n + 1
let compare a b = a * b
let flush n = n
type string = A | B
let f () = let x = A in flush (compare (print_int 4) (match x with A -> 2 | B -> 3))
""", "f", [], 10, False),
    ("not taken for commands", """let f () =
  let s = "function mcaml:g" in
  let t = "return run " ^ s in
  print_endline t; print_endline "$ret vars"; print_endline "$(a)";
  print_string "schedule function mcaml:f 1t"; print_newline ();
  if t = "return run function mcaml:g" then String.length t else 0
let g () = print_endline "g ran"
""", "f", ["return run function mcaml:g", "$ret vars", "$(a)",
           "schedule function mcaml:f 1t"], 27, False),
]


def compile_src(path, out, env):
    e = {k: v for k, v in os.environ.items() if not k.startswith("MCAML_")}
    e.update(env)
    p = subprocess.run([os.path.join(REPO, "mcaml"), path, "-o", out],
                       capture_output=True, text=True, env=e)
    return p.stderr if p.returncode else None


def run(w, name):
    sim.run_function(w, name)
    ticks = 0
    while w.scheduled and ticks < 50_000:
        todo, w.scheduled = w.scheduled, []
        for t in dict.fromkeys(todo):
            sim.run_function(w, t)
        ticks += 1
    return ticks


def suite(name):
    """The OCaml suite under one build, in this process."""
    env = CONFIGS[name]
    out = tempfile.mkdtemp(prefix="mcstr_")
    try:
        src = os.path.join(REPO, "scripts", "tests", "test_strings.mcaml")
        err = compile_src(src, out, env)
        if err:
            return f"{name}: does not compile: {err}"
        p = subprocess.run(
            [sys.executable, os.path.join(REPO, "tools", "sim_check_strings.py"), out],
            capture_output=True, text=True)
        return None if p.returncode == 0 else f"{name}: {p.stdout[-1500:]}{p.stderr[-800:]}"
    finally:
        shutil.rmtree(out, ignore_errors=True)


def programs(config):
    env, bad, paused = CONFIGS[config], [], 0
    sys.setrecursionlimit(20000)
    for name, src, entry, chat, ret, stops in PROGRAMS:
        out = tempfile.mkdtemp(prefix="mcstr_")
        try:
            path = os.path.join(out, "p.mcaml")
            with open(path, "w", encoding="utf-8") as f:
                f.write(src)
            err = compile_src(path, out, env)
            if err:
                bad.append(f"{config}, {name}: {err}")
                continue
            sim.DIR = out
            w = sim.World()
            if config != "legacy":
                w.chain_limit = 65536
            if os.path.exists(os.path.join(out, "__globals_init.mcfunction")):
                run(w, "__globals_init")
            if name == "load" and w.chat != ["hi", "a-b3"]:
                bad.append(f"{config}, {name}: at load {w.chat}")
            lits = len(w.storage.get("mcaml:rt", {}).get("lits", []))
            for again in (1, 2):
                w.chat.clear()
                paused += run(w, entry) > 0
                got = [str(c) for c in w.chat]
                if stops and config == "legacy":
                    ok = got[:len(chat)] == chat
                else:
                    cells = len(w.storage.get("mcaml:objpool", {}).get("cells", []))
                    ok = (got == chat and cells in (0, lits)
                          and not w.scores.get("$busy")
                          and not w.storage.get("mcaml:out", {}).get("line")
                          and (ret is None or w.scores.get("$ret") == ret))
                if not ok or w.chain_aborts:
                    bad.append(f"{config}, {name}, run {again}: chat {got}, "
                               f"$ret {w.scores.get('$ret')}")
        finally:
            shutil.rmtree(out, ignore_errors=True)
    if config.startswith(("tiny", "cuts")) and paused < 4:
        bad.append(f"{config}: only {paused} runs paused")
    return bad


def packed() -> list:
    """The packed program stores its literals when it is loaded."""
    with tempfile.TemporaryDirectory() as d:
        out, pack = os.path.join(d, "out"), os.path.join(d, "pack")
        subprocess.run([os.path.join(REPO, "mcaml"), "-o", out], check=True,
                       text=True, stdout=subprocess.DEVNULL,
                       input='let f () = print_endline "a"\n')
        subprocess.run([sys.executable, os.path.join(REPO, "tools", "pack_datapack.py"),
                        "--input", out, "--name", "t", "--output", pack],
                       check=True, stdout=subprocess.DEVNULL)
        data = os.path.join(pack, "data")
        with open(os.path.join(data, "minecraft/tags/function/load.json")) as f:
            tag = json.load(f)["values"]
        with open(os.path.join(data, "mcaml/function/__globals_init.mcfunction")) as f:
            first = f.readline().strip()
    ok = (tag == ["mcaml:init", "mcaml:__globals_init"]
          and first == "function mcaml:__strings_init")
    return [] if ok else [f"packed: load tag {tag}, first line {first!r}"]


def main() -> int:
    jobs = int(sys.argv[2]) if sys.argv[1:2] == ["--jobs"] else 3
    bad = packed()
    with concurrent.futures.ProcessPoolExecutor(jobs) as pool:
        for r in pool.map(suite, CONFIGS):
            if r:
                bad.append(r)
        for r in pool.map(programs, CONFIGS):
            bad += r
    for b in bad:
        print("FAIL:", b)
    print(f"test_strings: {len(CONFIGS)} builds, {len(PROGRAMS)} programs each: "
          + ("ok" if not bad else f"{len(bad)} failures"))
    return 1 if bad else 0


if __name__ == "__main__":
    sys.exit(main())
