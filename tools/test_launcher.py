#!/usr/bin/env python3
"""Offline checks for manifest.json and the in-game launcher
(tools/mcaml_launcher.py, pack_datapack.py --launcher). Run from
verify_canary.py; the real-server counterpart (load errors, parser,
lectern, dialogs, multi-tick runs, several versions) is
verify/launcher_server.py.

  - manifest.json of scripts/tests/test_launcher.mcaml: entries, source
    parameter names, types, public flags, `schedules`, in flat and nested
    layouts (every listed file exists in the build).
  - the packed launcher: pack.mcmeta overlays, load/tick tags, dialogs are
    valid JSON whose run templates carry a $(…) variable, and every
    `function mcaml:…` a launcher file names exists in the pack — checked
    for each overlay combination a game version can see.
  - in sim.py, every entry run through the launcher (`__ui/run/<f>` from
    `$ui_a<k>`) gives the same `$ret` as calling it directly, the float
    display string, and Stop/Restart.
  - packer options: --launcher-entries order/filter and errors, a build
    with an `__ui` function is refused, a plain pack has no launcher.

    python3 tools/test_launcher.py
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
sys.path.insert(0, os.path.join(REPO, "tools"))
import sim  # noqa: E402
import mcaml_launcher  # noqa: E402

MCAML = os.path.join(REPO, "_build", "default", "src", "main.exe")
PROGRAM = os.path.join(REPO, "scripts", "tests", "test_launcher.mcaml")
PACKER = os.path.join(REPO, "tools", "pack_datapack.py")

fails = []


def check(what, ok, detail=""):
    if not ok:
        fails.append(what)
        print(f"FAIL {what}" + (f": {detail}" if detail else ""))


def compile_(src, out, env=None):
    r = subprocess.run([MCAML, src, "-o", out], capture_output=True, text=True,
                       env=dict(os.environ, **(env or {})))
    if r.returncode:
        sys.exit(f"compile failed: {r.stderr}")
    return json.load(open(os.path.join(out, "manifest.json")))


def pack(build, out, *extra):
    return subprocess.run([sys.executable, PACKER, "--input", build, "--name", "t",
                           "--output", out + "/", *extra],
                          capture_output=True, text=True)


def files_in(d):
    return {os.path.relpath(os.path.join(r, n), d).replace(os.sep, "/")
            for r, _, ns in os.walk(d) for n in ns}


def manifest_checks(work):
    m = compile_(PROGRAM, os.path.join(work, "flat"),
                 {"MCAML_TICK_COMMANDS": "300"})
    got = {e["name"]: e for e in m["entries"]}
    check("manifest entries in source order",
          [e["name"] for e in m["entries"]] ==
          ["fib", "add3", "is_even", "pick", "scale", "answer", "shout",
           "count_up", "length"], [e["name"] for e in m["entries"]])
    want = {
        "fib": ([("n", "int")], "int", False, []),
        "add3": ([("a", "int"), ("b", "int"), ("c", "int")], "int", True, []),
        "is_even": ([("n", "int")], "bool", True, []),
        "pick": ([("flag", "bool"), ("a", "int"), ("b", "int")], "int", True, []),
        "scale": ([("x", "float"), ("k", "int")], "float", True, []),
        "answer": ([], "int", True, []),
        "shout": ([("n", "int")], "unit", True, []),
        "count_up": ([("n", "int"), ("acc", "int")], "int", True, ["count_up"]),
        "length": ([("l", "list")], "int", False, []),
    }
    for name, (params, ret, public, sched) in want.items():
        e = got.get(name, {})
        have = ([(p["name"], p["type"]) for p in e.get("params", [])],
                e.get("returns"), e.get("public"), e.get("schedules"))
        check(f"manifest entry {name}", have == (params, ret, public, sched),
              f"{have}")
    check("manifest scheduled / tick_counters",
          m["scheduled"] == ["count_up"]
          and m["tick_counters"] == ["$tick_iters_count_up"]
          and m["globals_init"] is None, f"{m}")

    # A program with globals, for-loop helpers and tick_split continuations,
    # flat and nested: every name the manifest gives is a file of the build.
    demo = os.path.join(REPO, "scripts", "demos", "demo_classifier.mcaml")
    for label, env in (("flat", {}), ("nested", {"MCAML_NESTED_FILES": "1"})):
        out = os.path.join(work, f"demo_{label}")
        m = compile_(demo, out, dict(env, MCAML_TICK_BUDGET="200"))
        have = {f[:-len(".mcfunction")] for f in files_in(out)
                if f.endswith(".mcfunction")}
        named = ([e["file"] for e in m["entries"]] + m["scheduled"]
                 + [s for e in m["entries"] for s in e["schedules"]])
        check(f"demo_classifier ({label}): manifest names are files",
              all(n in have for n in named),
              [n for n in named if n not in have])
        check(f"demo_classifier ({label}): main may span ticks",
              bool(m["entries"] and m["entries"][-1]["schedules"]), f"{m}")
        if label == "nested":
            check("nested: scheduled names are nested paths",
                  any("/" in s for s in m["scheduled"]), m["scheduled"])

    # A build that fails to compile writes no manifest.
    out = os.path.join(work, "bad")
    r = subprocess.run([MCAML, "-o", out], input="fun f(): int = g()\n",
                       capture_output=True, text=True)
    check("failed compile writes no manifest",
          r.returncode != 0 and not os.path.exists(os.path.join(out, "manifest.json")))


def overlay_views(packdir):
    """{label: {function id: path}} for every combination of overlays a game
    version sees (base alone, base + each overlay that version range enables),
    by data format."""
    meta = json.load(open(os.path.join(packdir, "pack.mcmeta")))
    overlays = meta.get("overlays", {}).get("entries", [])
    views = {}
    for fmt in sorted({48, 61, 70, 71, 79, 80, 93, 94, 121}):
        active = [o["directory"] for o in overlays
                  if o["min_format"] <= fmt <= o["max_format"]]
        fns = {}
        for root in [""] + active:     # later overlays win
            fdir = os.path.join(packdir, root, "data", "mcaml", "function")
            for f in files_in(fdir) if os.path.isdir(fdir) else ():
                if f.endswith(".mcfunction"):
                    fns[f[:-len(".mcfunction")]] = os.path.join(fdir, f)
        views[fmt] = fns
    return views


REF = re.compile(r"function mcaml:([a-z0-9_./-]+)")


def pack_checks(work):
    build = os.path.join(work, "flat")
    out = os.path.join(work, "pack")
    r = pack(build, out, "--launcher")
    check("pack --launcher succeeds", r.returncode == 0, r.stderr)
    meta = json.load(open(os.path.join(out, "pack.mcmeta")))
    dirs = {o["directory"]: (o["min_format"], o["max_format"])
            for o in meta["overlays"]["entries"]}
    check("overlays: legacy text <= 70, dialogs 80..121",
          dirs.get(mcaml_launcher.OVERLAY_LEGACY_TEXT) == (48, 70)
          and dirs.get(mcaml_launcher.OVERLAY_DIALOGS) == (80, 121), f"{dirs}")
    tags = os.path.join(out, "data", "minecraft", "tags", "function")
    check("load tag runs init then the launcher",
          json.load(open(os.path.join(tags, "load.json")))["values"]
          == ["mcaml:init", "mcaml:__ui/load"])
    check("tick tag runs the launcher",
          json.load(open(os.path.join(tags, "tick.json")))["values"]
          == ["mcaml:__ui/tick"])

    # Every reference resolves, in every version's view of the pack.
    for fmt, fns in overlay_views(out).items():
        dangling = set()
        for name, path in fns.items():
            if not name.startswith("__ui/"):
                continue
            for line in open(path):
                if line.startswith("$"):
                    continue        # macro dispatch: parse/dispatch, by design
                for ref in REF.findall(line):
                    if ref not in fns:
                        dangling.add(f"{name} -> {ref}")
        check(f"format {fmt}: every launcher function reference resolves",
              not dangling, sorted(dangling)[:5])
        legacy = fmt <= 70
        text = "".join(open(p).read() for n, p in fns.items()
                       if n.startswith("__ui/"))
        check(f"format {fmt}: text components use the "
              f"{'legacy' if legacy else 'SNBT'} event syntax",
              ("clickEvent" in text) == legacy and ("click_event" in text) != legacy)
        if legacy:
            # Pre-1.21.5 SNBT knows only \" and \\: any other escape fails
            # the whole function file at load.
            bad = re.findall(r'\\[^"\\]', text.replace("\\\\", ""))
            check(f"format {fmt}: no SNBT escapes the old parser rejects",
                  not bad, bad[:5])
        check(f"format {fmt}: [Form] button only with dialogs",
              ("show_dialog" in text) == (fmt >= 80))

    dlg = os.path.join(out, mcaml_launcher.OVERLAY_DIALOGS, "data", "mcaml",
                       "dialog", "launcher")
    names = sorted(f for f in os.listdir(dlg))
    check("a dialog per entry with parameters, plus main",
          names == sorted(["main.json", "fib.json", "add3.json", "is_even.json",
                           "pick.json", "scale.json", "shout.json",
                           "count_up.json"]), names)
    for n in names:
        d = json.load(open(os.path.join(dlg, n)))
        acts = [d["action"]] if "action" in d else d.get("actions", [])
        for a in acts:
            act = a["action"]
            if act["type"] == "minecraft:dynamic/run_command":
                check(f"dialog {n}: template has a variable",
                      "$(" in act["template"], act["template"])
            if act["type"] == "minecraft:show_dialog":
                check(f"dialog {n}: target exists",
                      os.path.exists(os.path.join(
                          dlg, act["dialog"].split("/")[-1] + ".json")))
    return out


def sim_checks(work, packdir):
    build = os.path.join(work, "flat")
    fdir = os.path.join(packdir, "data", "mcaml", "function")

    def direct(fn, args):
        sim.DIR = build
        w = sim.World()
        for k, v in enumerate(args):
            w.scores[f"param_{k}"] = v
        sim.run_function(w, fn)
        return w.scores.get("$ret")

    def launch(fn, args):
        sim.DIR = fdir
        w = sim.World()
        for k, v in enumerate(args):
            w.scores[f"$ui_a{k}"] = v
        sim.run_function(w, f"__ui/run/{fn}")
        return w

    cases = [("fib", [10], [10]), ("add3", [4, -9, 100], [4, -9, 100]),
             ("is_even", [7], [7]), ("is_even", [8], [8]),
             ("pick", [5, 3, 8], [1, 3, 8]), ("pick", [0, 3, 8], [0, 3, 8]),
             ("scale", [2, 3], [2 * 65536, 3]), ("answer", [], []),
             ("count_up", [10, 1], [10, 1])]
    for fn, ui_args, call_args in cases:
        w = launch(fn, ui_args)
        want = direct(fn, call_args)
        check(f"sim: launcher {fn}{tuple(ui_args)} = {want}",
              w.scores.get("$ui_ret") == want and w.scores.get("$ui_status") == 1
              and [w.scores.get(f"$ui_l{k}") for k in range(len(ui_args))] == ui_args,
              f"{w.scores.get('$ui_ret')} status {w.scores.get('$ui_status')}")
    for x, k, s in ((2, 3, "6.2500"), (-1, 1, "-0.7500"), (0, 0, "0.2500")):
        w = launch("scale", [x, k])
        got = w.storage.get("mcaml:ui", {}).get("f", {}).get("s")
        check(f"sim: float display scale({x}, {k}) = {s}", got == s, got)
    w = launch("shout", [1])
    check("sim: unit entry runs (say)", w.say == ["positive"], w.say)

    # Stop zeroes the loop counter and marks a running run stopped;
    # Restart re-runs the last entry with its arguments.
    sim.DIR = fdir
    w = sim.World()
    w.scores.update({"$ui_status": 2, "$tick_iters_count_up": 17})
    sim.run_function(w, "__ui/stop_quiet")
    check("sim: stop", w.scores.get("$ui_status") == 3
          and w.scores.get("$tick_iters_count_up") == 0, f"{w.scores}")
    w = launch("fib", [12])
    w.scores["$ui_ret"] = 0
    w.storage.setdefault("mcaml:stk", {})["frames"] = [1]
    sim.run_function(w, "__ui/restart")
    check("sim: restart re-runs fib(12) after init",
          w.scores.get("$ui_ret") == 144
          and w.storage.get("mcaml:stk", {}).get("frames") == [], f"{w.scores}")


def option_checks(work):
    build = os.path.join(work, "flat")
    out = os.path.join(work, "pack_sel")
    r = pack(build, out, "--launcher", "--launcher-entries", "count_up,fib")
    check("--launcher-entries succeeds", r.returncode == 0, r.stderr)
    run = sorted(f for f in files_in(os.path.join(out, "data/mcaml/function/__ui/run")))
    check("--launcher-entries keeps only those", run == ["count_up.mcfunction",
                                                         "fib.mcfunction"], run)
    trig = open(os.path.join(out, "data/mcaml/function/__ui/from_triggers.mcfunction")).read()
    check("--launcher-entries menu order",
          "matches 100 run return run function mcaml:__ui/run/count_up" in trig
          and "matches 101 run return run function mcaml:__ui/run/fib" in trig)
    r = pack(build, os.path.join(work, "pack_bad"), "--launcher",
             "--launcher-entries", "fib,nope")
    check("--launcher-entries with an unknown name fails",
          r.returncode != 0 and "nope" in r.stderr, r.stderr)
    r = pack(build, os.path.join(work, "pack_nd"), "--launcher", "--no-dialogs")
    check("--no-dialogs: no dialog overlay",
          r.returncode == 0 and not os.path.exists(os.path.join(
              work, "pack_nd", mcaml_launcher.OVERLAY_DIALOGS)))
    r = pack(build, os.path.join(work, "pack_plain"))
    plain = files_in(os.path.join(work, "pack_plain"))
    check("plain pack has no launcher",
          r.returncode == 0 and not any("__ui" in f or "tick.json" in f
                                        for f in plain))
    r = pack(build, os.path.join(work, "pack_nol"), "--no-dialogs")
    check("--no-dialogs needs --launcher", r.returncode != 0)
    clash = os.path.join(work, "clash")
    shutil.copytree(build, clash)
    open(os.path.join(clash, "__ui.mcfunction"), "w").write("say x\n")
    r = pack(clash, os.path.join(work, "pack_clash"), "--launcher")
    check("refuses a build with an __ui function", r.returncode != 0, r.stderr)
    nomani = os.path.join(work, "nomani")
    shutil.copytree(build, nomani)
    os.remove(os.path.join(nomani, "manifest.json"))
    r = pack(nomani, os.path.join(work, "pack_nm"), "--launcher")
    check("--launcher without manifest.json fails clearly",
          r.returncode != 0 and "manifest.json" in r.stderr, r.stderr)
    # Zips stay byte-identical across rebuilds with the launcher too.
    z1, z2 = os.path.join(work, "a.zip"), os.path.join(work, "b.zip")
    subprocess.run([sys.executable, PACKER, "--input", build, "--name", "t",
                    "--output", z1, "--launcher"], check=True, capture_output=True)
    subprocess.run([sys.executable, PACKER, "--input", build, "--name", "t",
                    "--output", z2, "--launcher"], check=True, capture_output=True)
    check("zip output deterministic", open(z1, "rb").read() == open(z2, "rb").read())


def main():
    work = tempfile.mkdtemp(prefix="mcaml_test_launcher_")
    try:
        manifest_checks(work)
        packdir = pack_checks(work)
        sim_checks(work, packdir)
        option_checks(work)
    finally:
        shutil.rmtree(work, ignore_errors=True)
    if fails:
        print(f"test_launcher: {len(fails)} failure(s)")
        return 1
    print("test_launcher: manifest, pack layout, references in every "
          "version view, sim runs, packer options: all ok")
    return 0


if __name__ == "__main__":
    sys.exit(main())
