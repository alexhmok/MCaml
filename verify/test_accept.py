#!/usr/bin/env python3
"""accept.py end to end: a good rewrite is accepted and lands in the final
build, also one that adds a private loop (which must get a checkpoint); a
wrong one, a private loop with a wrong assumption, and files that belong to
nothing are refused and write nothing."""
import os
import shutil
import sys
import tempfile

import accept

PROG = """let relu (x : int) : int = if x >= 0 then x else 0
let rec loop (i : int) (acc : int) : int = if i <= 0 then acc else loop (i - 1) (acc + i % 7)
let rec tick (t : int) (score : int) : unit = cmd! "say tick"; cmd! "scoreboard players add ticks vars 1"; tick (t + 1) (score + 3)
let main (n : int) : int = let a = loop n 0 in let b = relu (n - 5) in a + b
"""
S = "scoreboard players "
RELU = [S + "set $ret vars 0", S + "operation $ret vars > param_0 vars"]
# loop with one loop of its own that relies on the constants loop() sets.
LOOP = [S + "set $ref_licm_0 vars 0", S + "set $ref_licm_1 vars 1", S + "set $ref_licm_2 vars 7",
        "function mcaml:loop__fast"]


def fast(seven):
    return ["#! like loop__body",
            "#! given if score $ref_licm_0 vars matches 0 if score $ref_licm_1 vars matches 1 "
            f"if score $ref_licm_2 vars matches {seven}",
            # (Not `return run scoreboard …`: the original loop returns nothing.)
            f"execute if score param_0 vars matches ..0 run {S}operation $ret vars = param_1 vars",
            "execute if score param_0 vars matches ..0 run return 0",
            S + "operation $r4 vars = param_0 vars",
            S + "operation $r4 vars %= $ref_licm_2 vars",
            S + "operation param_1 vars += $r4 vars",
            S + "remove param_0 vars 1",
            "return run function mcaml:loop__fast"]


def tick(*lines):
    # (Not `add param_0 vars 1`: the constants are tick()'s, and somebody
    # else may call tick__body.)
    return {"tick__body": [*lines, S + "operation param_0 vars += $ref_licm_3 vars",
                           S + "operation param_1 vars += $ref_licm_4 vars",
                           "return run function mcaml:tick__body"]}


ADD = S + "add ticks vars 1"
CASES = [
    ("good", {"relu": RELU}, True),
    ("private loop", {"loop": LOOP, "loop__fast": fast(7)}, True),
    ("false assumption", {"loop": LOOP, "loop__fast": fast(8)}, False),
    ("endless", tick("say tick", ADD), True),
    ("endless, costlier", tick("say tick", ADD, *[S + "set $r0 vars 0"] * 40), False),
    ("endless, wrong score", tick("say tick", ADD, ADD), False),
    ("wrapper as the loop", {"tick": ["say tick", ADD, S + "add param_0 vars 1", S + "add param_1 vars 3",
                                      "return run function mcaml:tick"]}, False),
    ("uncalled file", {"relu": RELU, "relu__x": RELU}, False),
    ("wrong", {"relu": [S + "set $ret vars 1", RELU[1]]}, False),
    ("new call", {"relu": ["function mcaml:loop"] + RELU}, False),
    ("no such file", {"nope": RELU}, False),
]


def main():
    bad = 0
    tmp = tempfile.mkdtemp(prefix="test_accept_")
    prog = os.path.join(tmp, "p.mcaml")
    with open(prog, "w") as f:
        f.write(PROG)
    for name, files, want in CASES:
        rw, out = os.path.join(tmp, name + "_rw"), os.path.join(tmp, name + "_out")
        os.makedirs(rw)
        for fn, lines in files.items():
            with open(os.path.join(rw, fn + ".mcfunction"), "w") as f:
                f.write("\n".join(lines) + "\n")
        r = accept.accept(prog, rw, out)
        ok = r["accepted"] == want and os.path.exists(out) == want
        if name == "endless, costlier":  # and not for want of a proof
            ok = ok and "costlier" in r.get("reason", "")
        if ok and want:
            ok = r["final_runs"] > 0
            if "tick__body" in files:
                ok = r["endless_runs"] > 0
            elif "loop__fast" in files:
                with open(os.path.join(out, "loop__fast.mcfunction")) as f:
                    ok = ok and "$budget" in f.readline()
            else:
                with open(os.path.join(out, "relu.mcfunction")) as f:
                    ok = ok and f.read().splitlines()[-2:] == RELU
        print("PASS" if ok else "FAIL", name, r.get("reason", ""))
        bad += not ok
    shutil.rmtree(tmp, ignore_errors=True)
    return 1 if bad else 0


if __name__ == "__main__":
    sys.exit(main())
