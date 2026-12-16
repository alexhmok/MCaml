#!/usr/bin/env python3
"""In-game launcher for a compiled MCaml program (pack_datapack.py --launcher).

Reads the compiler's manifest.json and generates function files under
`mcaml:__ui/…`, plus dialogs `mcaml:launcher/…`. Players drive it with
`/trigger` (no op needed):

  /trigger mcaml            open the menu (clickable: Run / set args / Stop …)
  /trigger mcaml.a0 set 20  argument 0 for the next [Run] (mcaml.a1, … too)

and with a book: a book and quill whose first page reads `fib 20` (held,
anywhere in the inventory, or on a lectern picked with [Use lectern]) runs
`fib(20)`. Separators: spaces, newlines, commas and parentheses, so
`fib(20)` and `sum_to 10, 0` work. Values: ints (`-7`), `true`/`false` for
bool parameters, whole numbers for float parameters. The 1.21.6+ dialog
(pause menu → MCaml, the quick-actions key, or [Form] in the menu) offers
the same as a form; it submits through `/function`, so it needs op (or
cheats in single player).

Trigger codes (`/trigger mcaml set N`): 1 menu, 2 stop, 3 restart,
4 run the book you carry, 5 run the book on the chosen lectern, 6 choose
the lectern you are looking at, 100+i run entry i with the mcaml.aK values.

Runtime state lives in the `vars` objective under `$ui_*` holders and in
`storage mcaml:ui`. A run is synchronous: the entry is called from the
tick function and its `$ret` printed. An entry whose manifest `schedules`
list is non-empty may yield to later ticks; after the call the launcher
probes those functions with `schedule clear` (and re-schedules what it
found, measured on 26.3: the count comes back as the result), and reports
"still running" instead of a value — `$ret` is not the result then.

Version notes (data formats; measured on real servers by
verify/launcher_server.py): text components switched to SNBT with
`click_event`/`hover_event` in 1.21.5 (71), and 26.3 silently ignores the
old `clickEvent` keys, so the base pack uses the new form and an overlay
carries the legacy JSON form for formats < 71. SNBT `\\n` escapes are
also 71+ (1.21.4 rejects `\\t` and `\\n` with "Invalid escape sequence",
and one unparsable line fails the whole function), so the legacy
overlay's separator test has no newline or tab. Dialogs
exist from 1.21.6 (80); one malformed dialog stops the WORLD from loading,
so they live in an overlay limited to DIALOG_FORMATS, the range tested.
"""

import json

UI = "__ui"                      # function folder: mcaml:__ui/…
STORE = "mcaml:ui"               # launcher storage
TRIG = "mcaml"                   # command trigger objective
ARG_TRIG = "mcaml.a{}"           # argument trigger objectives
RUN_BASE = 100                   # trigger code of entry 0

LAUNCHABLE = {"int", "bool", "float"}

# Overlay ranges (inclusive data formats).
LEGACY_TEXT_FORMATS = (48, 70)   # before 1.21.5: JSON text, camelCase events
DIALOG_FORMATS = (80, 121)       # 1.21.6 .. 26.3


# ---------------------------------------------------------------- text

class Text:
    """Renders tellraw components in both syntaxes."""

    def __init__(self, legacy: bool):
        self.legacy = legacy

    def comp(self, text=None, color=None, run=None, suggest=None,
             hover=None, dialog=None, score=None, nbt=None, bold=False):
        c = {}
        if text is not None:
            c["text"] = text
        if score is not None:
            c["score"] = {"name": score, "objective": "vars"} \
                if isinstance(score, str) else \
                {"name": score[0], "objective": score[1]}
        if nbt is not None:
            c["storage"], c["nbt"] = STORE, nbt
        if color:
            c["color"] = color
        if bold:
            c["bold"] = True
        if run is not None or suggest is not None or dialog is not None:
            if dialog is not None:
                ev = {"action": "show_dialog", "dialog": dialog}
            else:
                action = "run_command" if run is not None else "suggest_command"
                cmd = run if run is not None else suggest
                ev = ({"action": action, "value": cmd} if self.legacy
                      else {"action": action, "command": cmd})
            c["clickEvent" if self.legacy else "click_event"] = ev
        if hover is not None:
            c["hoverEvent" if self.legacy else "hover_event"] = (
                {"action": "show_text", "contents": hover} if self.legacy
                else {"action": "show_text", "value": hover})
        return c

    def tellraw(self, target, *parts):
        parts = [p if isinstance(p, dict) else {"text": p} for p in parts]
        return f"tellraw {target} " + json.dumps(
            [""] + parts, ensure_ascii=False, separators=(",", ":"))


def prefix(t: Text):
    return t.comp("[MCaml] ", color="gold")


def trig(code: int) -> str:
    return f"/trigger {TRIG} set {code}"


# ---------------------------------------------------------------- model

def launchable(entry) -> bool:
    return all(p["type"] in LAUNCHABLE for p in entry["params"])


def select_entries(manifest, only=None):
    """(launchable entries, the rest). `only`: names to keep, in that order."""
    entries = manifest["entries"]
    if only:
        by = {e["name"]: e for e in entries}
        missing = [n for n in only if n not in by]
        if missing:
            raise ValueError(f"--entries: no function {', '.join(missing)} in the "
                             "manifest")
        entries = [by[n] for n in only]
    ok = [e for e in entries if launchable(e)]
    rest = [e for e in entries if not launchable(e)]
    return ok, rest


def signature(e) -> str:
    return f"{e['name']}(" + ", ".join(f"{p['name']}: {p['type']}"
                                        for p in e["params"]) + ")"


def usage(e) -> str:
    ex = {"int": "10", "bool": "true", "float": "2"}
    return " ".join([e["name"]] + [ex[p["type"]] for p in e["params"]])


# ---------------------------------------------------------------- files

def generate(manifest: dict, only=None, has_init=True) -> dict:
    """{relative path in the pack: text}. Paths are under data/… (base)
    or <overlay>/data/… . Overlay directory names come from OVERLAYS."""
    ok, rest = select_entries(manifest, only)
    nargs = max([len(e["params"]) for e in ok] + [0])
    out = {}
    for legacy in (False, True):
        files = _functions(manifest, ok, rest, nargs, Text(legacy), legacy)
        for name, lines in files.items():
            text = "\n".join(lines) + "\n"
            path = f"data/mcaml/function/{UI}/{name}.mcfunction"
            if not legacy:
                out[path] = text
            elif out.get(path) != text:
                out[f"{OVERLAY_LEGACY_TEXT}/{path}"] = text
    # Dialogs: a base stub for the menu's [Form] line, the real one in the
    # dialog overlay.
    out[f"{OVERLAY_DIALOGS}/data/mcaml/function/{UI}/menu_form.mcfunction"] = (
        Text(False).tellraw("@s", "  ", Text(False).comp(
            "[Form]", color="light_purple", dialog="mcaml:launcher/main",
            hover="Open the launcher as a form (needs op to run)")) + "\n")
    for path, obj in _dialogs(ok).items():
        out[f"{OVERLAY_DIALOGS}/{path}"] = json.dumps(obj, indent=2) + "\n"
    return out


OVERLAY_LEGACY_TEXT = "mcaml_ui_legacy_text"
OVERLAY_DIALOGS = "mcaml_ui_dialogs"
OVERLAYS = [(OVERLAY_LEGACY_TEXT, LEGACY_TEXT_FORMATS),
            (OVERLAY_DIALOGS, DIALOG_FORMATS)]

LOAD_FUNCTION = f"mcaml:{UI}/load"
TICK_FUNCTION = f"mcaml:{UI}/tick"


def _functions(manifest, ok, rest, nargs, t: Text, legacy: bool) -> dict:
    f = {}
    P = prefix(t)
    fn = lambda name: f"function mcaml:{UI}/{name}"

    # -- load / tick / handle
    f["load"] = [f"scoreboard objectives add {TRIG} trigger \"MCaml\""] + [
        f"scoreboard objectives add {ARG_TRIG.format(k)} trigger"
        for k in range(nargs)] + [
        t.tellraw("@a", P, f"{len(ok)} program(s) ready. ",
                  t.comp("[open menu]", color="aqua", run=trig(1),
                         hover="or type /trigger mcaml"))]
    f["tick"] = [f"scoreboard players enable @a {TRIG}"] + [
        f"scoreboard players enable @a {ARG_TRIG.format(k)}"
        for k in range(nargs)] + [
        f"scoreboard players set @a[scores={{{TRIG}=..-1}}] {TRIG} 0",
        f"execute as @a[scores={{{TRIG}=1..}}] at @s run {fn('handle')}"]
    f["handle"] = [
        f"scoreboard players operation $ui_cmd vars = @s {TRIG}",
        f"scoreboard players set @s {TRIG} 0",
        f"execute if score $ui_cmd vars matches 1 run return run {fn('menu')}",
        f"execute if score $ui_cmd vars matches 2 run return run {fn('stop')}",
        f"execute if score $ui_cmd vars matches 3 run return run {fn('restart')}",
        f"execute if score $ui_cmd vars matches 4 run return run {fn('book/held')}",
        f"execute if score $ui_cmd vars matches 5 run return run {fn('book/lectern')}",
        f"execute if score $ui_cmd vars matches 6 run return run {fn('book/pick')}",
        f"execute if score $ui_cmd vars matches {RUN_BASE}.. run return run "
        f"{fn('from_triggers')}",
        t.tellraw("@s", P, "unknown command; ",
                  t.comp("[open menu]", color="aqua", run=trig(1)))]
    ft = []
    for k in range(nargs):
        a = ARG_TRIG.format(k)
        ft += [f"scoreboard players add @s {a} 0",
               f"scoreboard players operation $ui_a{k} vars = @s {a}"]
    for i, e in enumerate(ok):
        ft.append(f"execute if score $ui_cmd vars matches {RUN_BASE + i} run "
                  f"return run {fn('run/' + e['name'])}")
    ft.append(t.tellraw("@s", P, "no such program; ",
                        t.comp("[open menu]", color="aqua", run=trig(1))))
    f["from_triggers"] = ft

    # -- run / report, per entry
    for i, e in enumerate(ok):
        name = e["name"]
        r = [f"scoreboard players set $ui_last vars {RUN_BASE + i}"]
        for k, p in enumerate(e["params"]):
            r.append(f"scoreboard players operation $ui_l{k} vars = $ui_a{k} vars")
            r.append(f"scoreboard players operation param_{k} vars = $ui_a{k} vars")
            if p["type"] == "bool":
                r.append(f"execute unless score param_{k} vars matches 0 run "
                         f"scoreboard players set param_{k} vars 1")
            elif p["type"] == "float":
                r.append("scoreboard players set $ui_q vars 65536")
                r.append(f"scoreboard players operation param_{k} vars *= $ui_q vars")
        r.append(f"function mcaml:{e['file']}")
        r.append("scoreboard players operation $ui_ret vars = $ret vars")
        r.append("scoreboard players set $ui_status vars 1")
        for s in e["schedules"]:
            r += [f"execute store result score $ui_pend vars run schedule clear "
                  f"mcaml:{s}",
                  f"execute if score $ui_pend vars matches 1.. run "
                  f"schedule function mcaml:{s} 1t append",
                  "execute if score $ui_pend vars matches 1.. run "
                  "scoreboard players set $ui_status vars 2"]
        r.append(fn(f"report/{name}"))
        f[f"run/{name}"] = r

        args = []
        for k, p in enumerate(e["params"]):
            if k:
                args.append(", ")
            args.append(t.comp(score=f"$ui_l{k}"))
        call = [t.comp(name, color="aqua"), "("] + args + [")"]
        st = "execute if score $ui_status vars matches"
        rep = [f"{st} 2 run return run " +
               t.tellraw("@s", P, *call, " is still running on later ticks ",
                         t.comp("[Stop]", color="red", run=trig(2))),
               f"{st} 3 run return run " +
               t.tellraw("@s", P, *call, " was stopped")]
        done = f"{st} 1 "
        ret = e["returns"]
        if ret == "int":
            rep.append(done + "run " + t.tellraw(
                "@s", P, *call, " = ", t.comp(score="$ui_ret", color="green")))
        elif ret == "bool":
            for cond, word in (("if", "true"), ("unless", "false")):
                rep.append(done + f"{cond} score $ui_ret vars matches 1 run " +
                           t.tellraw("@s", P, *call, " = ",
                                     t.comp(word, color="green")))
        elif ret == "float":
            rep.append(done + "run " + fn("show_float"))
            rep.append(done + "run " + t.tellraw(
                "@s", P, *call, " = ", t.comp(nbt="f.s", color="green")))
        elif ret == "unit":
            rep.append(done + "run " + t.tellraw("@s", P, *call, " done"))
        else:
            rep.append(done + "run " + t.tellraw(
                "@s", P, *call, f" done (returns a {ret}; not shown)"))
        f[f"report/{name}"] = rep

    # -- float formatting: $ui_ret (Q16.16) -> storage mcaml:ui f.s "-1.2500"
    f["show_float"] = [
        "data modify storage mcaml:ui f set value {sign:\"\",pad:\"\"}",
        "scoreboard players operation $ui_fv vars = $ui_ret vars",
        "execute if score $ui_fv vars matches ..-1 run data modify storage "
        "mcaml:ui f.sign set value \"-\"",
        "scoreboard players set $ui_q vars -1",
        "execute if score $ui_fv vars matches ..-1 run scoreboard players "
        "operation $ui_fv vars *= $ui_q vars",
        "scoreboard players set $ui_q vars 65536",
        "scoreboard players operation $ui_fi vars = $ui_fv vars",
        "scoreboard players operation $ui_fi vars /= $ui_q vars",
        "scoreboard players operation $ui_ff vars = $ui_fv vars",
        "scoreboard players operation $ui_ff vars %= $ui_q vars",
        "scoreboard players set $ui_q vars 10000",
        "scoreboard players operation $ui_ff vars *= $ui_q vars",
        "scoreboard players set $ui_q vars 65536",
        "scoreboard players operation $ui_ff vars /= $ui_q vars",
        "execute if score $ui_ff vars matches ..999 run data modify storage "
        "mcaml:ui f.pad set value \"0\"",
        "execute if score $ui_ff vars matches ..99 run data modify storage "
        "mcaml:ui f.pad set value \"00\"",
        "execute if score $ui_ff vars matches ..9 run data modify storage "
        "mcaml:ui f.pad set value \"000\"",
        "execute store result storage mcaml:ui f.i int 1 run scoreboard "
        "players get $ui_fi vars",
        "execute store result storage mcaml:ui f.f int 1 run scoreboard "
        "players get $ui_ff vars",
        fn("show_float_m") + " with storage mcaml:ui f"]
    f["show_float_m"] = [
        "$data modify storage mcaml:ui f.s set value \"$(sign)$(i).$(pad)$(f)\""]

    # -- menu
    m = [t.tellraw("@s", t.comp("──── MCaml ────", color="gold", bold=True))]
    for k in range(nargs):
        m.append(f"scoreboard players add @s {ARG_TRIG.format(k)} 0")
    for i, e in enumerate(ok):
        parts = ["  ", t.comp(e["name"], color="aqua",
                              hover=signature(e)), "("]
        for k, p in enumerate(e["params"]):
            if k:
                parts.append(", ")
            parts += [t.comp(p["name"] + "=", color="gray"),
                      t.comp(score=("@s", ARG_TRIG.format(k)), color="white")]
        parts += [") ", t.comp("[Run]", color="green", run=trig(RUN_BASE + i),
                               hover=f"Run {e['name']} with the values shown")]
        for k, p in enumerate(e["params"]):
            parts += [" ", t.comp(f"[set {p['name']}]", color="yellow",
                                  suggest=f"/trigger {ARG_TRIG.format(k)} set ",
                                  hover=f"{p['name']}: {p['type']}"
                                  + (" (0 = false, 1 = true)" if p["type"] == "bool"
                                     else " (whole number)" if p["type"] == "float"
                                     else ""))]
        m.append(t.tellraw("@s", *parts))
    if rest:
        m.append(t.tellraw("@s", t.comp(
            "  not startable from here (array/list/closure/… parameters): "
            + ", ".join(e["name"] for e in rest), color="gray")))
    if not ok:
        m.append(t.tellraw("@s", t.comp("  (this program has no functions "
                                        "with int/bool/float parameters)",
                                        color="gray")))
    m.append(t.tellraw(
        "@s", "  ",
        t.comp("[Stop]", color="red", run=trig(2),
               hover="Cancel everything still running on later ticks"), " ",
        t.comp("[Restart]", color="gold", run=trig(3),
               hover="Stop, reset the program's memory, run the last program again"),
        " ", t.comp("[Run book]", color="light_purple", run=trig(4),
                    hover="Run the first page of the book and quill you carry, "
                          "e.g. \"fib 20\""),
        " ", t.comp("[Run lectern]", color="light_purple", run=trig(5),
                    hover="Run the first page of the book on the chosen lectern"),
        " ", t.comp("[Use lectern]", color="dark_purple", run=trig(6),
                    hover="Choose the lectern you are looking at")))
    m.append(fn("menu_form"))
    m.append(fn("probe"))
    for i, e in enumerate(ok):
        m.append(f"execute if score $ui_last vars matches {RUN_BASE + i} run "
                 f"{fn('report/' + e['name'])}")
    f["menu"] = m
    f["menu_form"] = ["# [Form] button: filled in by the 1.21.6+ dialog overlay"]

    # probe: is a run still going? (re-schedules what it finds)
    pr = ["execute unless score $ui_status vars matches 2 run return 0",
          "scoreboard players set $ui_status vars 1"]
    for s in manifest["scheduled"]:
        pr += [f"execute store result score $ui_pend vars run schedule clear mcaml:{s}",
               f"execute if score $ui_pend vars matches 1.. run "
               f"schedule function mcaml:{s} 1t append",
               "execute if score $ui_pend vars matches 1.. run "
               "scoreboard players set $ui_status vars 2"]
    f["probe"] = pr

    # -- stop / restart
    st = [f"schedule clear mcaml:{s}" for s in manifest["scheduled"]]
    st += [f"scoreboard players set {c} vars 0" for c in manifest["tick_counters"]]
    st.append("execute if score $ui_status vars matches 2 run "
              "scoreboard players set $ui_status vars 3")
    f["stop_quiet"] = st or ["# nothing in this program runs on later ticks"]
    f["stop"] = [fn("stop_quiet"),
                 t.tellraw("@s", P, "stopped everything scheduled for later ticks")]
    rs = ["execute unless score $ui_last vars matches 1.. run return run " +
          t.tellraw("@s", P, "nothing to restart yet: run a program first"),
          fn("stop_quiet"),
          "function mcaml:init"]
    if manifest.get("globals_init"):
        rs.append(f"function mcaml:{manifest['globals_init']}")
    rs += [f"scoreboard players operation $ui_a{k} vars = $ui_l{k} vars"
           for k in range(nargs)]
    rs.append(t.tellraw("@s", P, "restarted"))
    for i, e in enumerate(ok):
        rs.append(f"execute if score $ui_last vars matches {RUN_BASE + i} run "
                  f"return run {fn('run/' + e['name'])}")
    f["restart"] = rs

    # -- books
    wb = 'components."minecraft:writable_book_content".pages[0].raw'
    sb = 'components."minecraft:written_book_content".pages[0].raw'
    f["book/held"] = [
        f"data remove storage {STORE} s",
        f"data modify storage {STORE} s set from entity @s SelectedItem.{wb}",
        f"execute unless data storage {STORE} s run data modify storage {STORE} s "
        f"set from entity @s SelectedItem.{sb}",
        f"execute unless data storage {STORE} s run data modify storage {STORE} s "
        f"set from entity @s Inventory[{{id:\"minecraft:writable_book\"}}].{wb}",
        f"execute unless data storage {STORE} s run data modify storage {STORE} s "
        f"set from entity @s Inventory[{{id:\"minecraft:written_book\"}}].{sb}",
        f"execute unless data storage {STORE} s run return run " +
        t.tellraw("@s", P, "carry a book and quill whose first page names a "
                  "program and its values, e.g. ",
                  t.comp(usage(ok[0]) if ok else "fib 20", color="aqua")),
        fn("parse/line")]
    f["book/lectern"] = [
        f"execute unless data storage {STORE} lectern run return run " +
        t.tellraw("@s", P, "no lectern chosen yet: look at one and click ",
                  t.comp("[Use lectern]", color="dark_purple", run=trig(6))),
        f"data remove storage {STORE} s",
        fn("book/lectern_m") + f" with storage {STORE} lectern",
        f"execute unless data storage {STORE} s run return run " +
        t.tellraw("@s", P, "the chosen lectern (",
                  t.comp(nbt="lectern.x"), " ", t.comp(nbt="lectern.y"), " ",
                  t.comp(nbt="lectern.z"), ") has no book, or is not loaded"),
        fn("parse/line")]
    f["book/lectern_m"] = [
        f"$data modify storage {STORE} s set from block $(x) $(y) $(z) Book.{wb}",
        f"$execute unless data storage {STORE} s run data modify storage {STORE} s "
        f"set from block $(x) $(y) $(z) Book.{sb}"]
    pick = []
    for step in range(1, 11):
        d = step / 2
        pick.append(f"execute anchored eyes positioned ^ ^ ^{d:g} align xyz "
                    f"if block ~ ~ ~ minecraft:lectern run return run "
                    f"{fn('book/pick_at')}")
    pick.append(t.tellraw("@s", P, "look at a lectern (within 5 blocks) and "
                          "try again"))
    f["book/pick"] = pick
    f["book/pick_at"] = [
        "summon minecraft:marker ~ ~ ~ {Tags:[\"mcaml_ui_probe\"]}",
        f"execute store result storage {STORE} lectern.x int 1 run data get entity "
        "@e[type=minecraft:marker,tag=mcaml_ui_probe,limit=1] Pos[0]",
        f"execute store result storage {STORE} lectern.y int 1 run data get entity "
        "@e[type=minecraft:marker,tag=mcaml_ui_probe,limit=1] Pos[1]",
        f"execute store result storage {STORE} lectern.z int 1 run data get entity "
        "@e[type=minecraft:marker,tag=mcaml_ui_probe,limit=1] Pos[2]",
        "kill @e[type=minecraft:marker,tag=mcaml_ui_probe]",
        t.tellraw("@s", P, "lectern chosen at ", t.comp(nbt="lectern.x"), " ",
                  t.comp(nbt="lectern.y"), " ", t.comp(nbt="lectern.z"), ". ",
                  t.comp("[Run lectern]", color="light_purple", run=trig(5)))]

    # -- parser over storage mcaml:ui s
    # A signed book's page before 1.21.5 is a JSON text component: plain
    # text is stored WITH its quotes ('"fib 20"', measured on 1.21.4).
    # Strip one surrounding pair; no program name starts with a quote.
    f["parse/line"] = [
        f"data modify storage {STORE} c set value \"\"",
        f"data modify storage {STORE} c set string storage {STORE} s 0 1",
        f"execute if data storage {STORE} {{c:'\"'}} run data modify storage "
        f"{STORE} s set string storage {STORE} s 1 -1",
        f"execute store result score $ui_n vars run data get storage {STORE} s",
        "scoreboard players set $ui_i vars 0",
        "scoreboard players set $ui_found vars 0",
        fn("parse/token"),
        "execute unless score $ui_ok vars matches 1 run return run " +
        t.tellraw("@s", P, "the page is empty; write e.g. ",
                  t.comp(usage(ok[0]) if ok else "fib 20", color="aqua")),
        fn("parse/dispatch") + f" with storage {STORE} tok",
        "execute unless score $ui_found vars matches 1 run " +
        t.tellraw("@s", P, "no program called ",
                  t.comp(nbt="tok.t", color="red"), "; ",
                  t.comp("[open menu]", color="aqua", run=trig(1)))]
    f["parse/dispatch"] = [f"$function mcaml:{UI}/book/entry/$(t)"]
    f["parse/token"] = [
        "scoreboard players set $ui_ok vars 0",
        fn("parse/skip"),
        "execute if score $ui_i vars >= $ui_n vars run return 0",
        "scoreboard players operation $ui_s vars = $ui_i vars",
        fn("parse/scan"),
        f"execute store result storage {STORE} sl.i int 1 run scoreboard players "
        "get $ui_s vars",
        f"execute store result storage {STORE} sl.j int 1 run scoreboard players "
        "get $ui_i vars",
        fn("parse/tok_m") + f" with storage {STORE} sl",
        "scoreboard players set $ui_ok vars 1"]
    f["parse/tok_m"] = [
        f"$data modify storage {STORE} tok.t set string storage {STORE} s $(i) $(j)"]
    f["parse/skip"] = [
        "execute if score $ui_i vars >= $ui_n vars run return 0",
        fn("parse/char"),
        "execute if score $ui_sep vars matches 0 run return 0",
        "scoreboard players add $ui_i vars 1",
        "return run " + fn("parse/skip")]
    f["parse/scan"] = [
        "execute if score $ui_i vars >= $ui_n vars run return 0",
        fn("parse/char"),
        "execute if score $ui_sep vars matches 1 run return 0",
        "scoreboard players add $ui_i vars 1",
        "return run " + fn("parse/scan")]
    f["parse/char"] = [
        f"execute store result storage {STORE} sl.i int 1 run scoreboard players "
        "get $ui_i vars",
        "scoreboard players operation $ui_j vars = $ui_i vars",
        "scoreboard players add $ui_j vars 1",
        f"execute store result storage {STORE} sl.j int 1 run scoreboard players "
        "get $ui_j vars",
        fn("parse/char_m") + f" with storage {STORE} sl",
        "scoreboard players set $ui_sep vars 0"] + [
        f"execute if data storage {STORE} {{c:{json.dumps(c)}}} run "
        "scoreboard players set $ui_sep vars 1"
        for c in [" ", ",", "(", ")"] + ([] if legacy else ["\n", "\t"])]
    f["parse/char_m"] = [
        f"$data modify storage {STORE} c set string storage {STORE} s $(i) $(j)"]
    f["parse/int"] = [
        "scoreboard players set $ui_ok vars 0",
        f"execute store success score $ui_ok vars run {fn('parse/int_m')} "
        f"with storage {STORE} tok"]
    f["parse/int_m"] = ["$scoreboard players set $ui_v vars $(t)", "return 1"]
    f["parse/bool"] = [
        "scoreboard players set $ui_ok vars 0",
        *[f"execute if data storage {STORE} tok{{t:\"{w}\"}} run "
          f"scoreboard players set $ui_v vars {v}"
          for w, v in (("true", 1), ("false", 0), ("1", 1), ("0", 0))],
        *[f"execute if data storage {STORE} tok{{t:\"{w}\"}} run "
          "scoreboard players set $ui_ok vars 1"
          for w in ("true", "false", "1", "0")]]

    # book/entry/<f>: parse the remaining tokens as <f>'s arguments
    for e in ok:
        n = len(e["params"])
        need = (f"{e['name']} needs {n} value{'s' if n != 1 else ''}"
                + (": " + ", ".join(f"{p['name']} ({p['type']})"
                                    for p in e["params"]) if n else ""))
        be = ["scoreboard players set $ui_found vars 1"]
        for k, p in enumerate(e["params"]):
            kind = "bool" if p["type"] == "bool" else "int"
            be += [fn("parse/token"),
                   "execute unless score $ui_ok vars matches 1 run return run " +
                   t.tellraw("@s", P, need, " — e.g. ",
                             t.comp(usage(e), color="aqua")),
                   fn(f"parse/{kind}"),
                   "execute unless score $ui_ok vars matches 1 run return run " +
                   t.tellraw("@s", P, f"{p['name']}: expected "
                             + ("true or false" if kind == "bool"
                                else "a whole number" if p["type"] == "float"
                                else "an int") + ", got ",
                             t.comp(nbt="tok.t", color="red")),
                   f"scoreboard players operation $ui_a{k} vars = $ui_v vars"]
        be += [fn("parse/token"),
               "execute if score $ui_ok vars matches 1 run return run " +
               t.tellraw("@s", P, f"too many values: {need} — e.g. ",
                         t.comp(usage(e), color="aqua")),
               fn(f"run/{e['name']}")]
        f[f"book/entry/{e['name']}"] = be

    # dialog submit: the form builds the same line a book holds
    f["dialog/submit"] = [f"$data modify storage {STORE} s set value \"$(line)\"",
                          fn("parse/line")]
    return f


def _dialogs(ok) -> dict:
    d = {}
    body = {"type": "minecraft:plain_message",
            "contents": "Pick a program. The form runs it through /function, "
                        "which needs op (or cheats in single player); without "
                        "it use /trigger mcaml in chat or a book."}
    # A dynamic/run_command template needs at least one $(…) variable
    # (26.3 rejects the dialog, and with it the world, otherwise), so an
    # entry without parameters runs straight from the main dialog through
    # its trigger code, which needs no op either.
    actions = [{"label": e["name"], "tooltip": signature(e),
                "action": ({"type": "minecraft:show_dialog",
                            "dialog": f"mcaml:launcher/{e['name']}"}
                           if e["params"] else
                           {"type": "minecraft:run_command",
                            "command": trig(RUN_BASE + i)})}
               for i, e in enumerate(ok)]
    actions += [
        {"label": "Stop", "action": {"type": "minecraft:run_command",
                                     "command": trig(2)}},
        {"label": "Restart", "action": {"type": "minecraft:run_command",
                                        "command": trig(3)}},
        {"label": "Chat menu", "action": {"type": "minecraft:run_command",
                                          "command": trig(1)}}]
    d["data/mcaml/dialog/launcher/main.json"] = {
        "type": "minecraft:multi_action", "title": "MCaml",
        "body": body, "columns": 2, "actions": actions,
        "exit_action": {"label": "Close"}}
    for e in ok:
        if not e["params"]:
            continue
        inputs = []
        for k, p in enumerate(e["params"]):
            inputs.append({"type": "minecraft:text", "key": f"a{k}",
                           "label": f"{p['name']} ({p['type']})",
                           "initial": "true" if p["type"] == "bool" else "0",
                           "max_length": 12})
        line = " ".join([e["name"]] + [f"$(a{k})" for k in range(len(e["params"]))])
        d[f"data/mcaml/dialog/launcher/{e['name']}.json"] = {
            "type": "minecraft:notice", "title": signature(e),
            "inputs": inputs,
            "action": {"label": "Run", "action": {
                "type": "minecraft:dynamic/run_command",
                "template": f"function mcaml:{UI}/dialog/submit {{line:\"{line}\"}}"}}}
    d["data/minecraft/tags/dialog/pause_screen_additions.json"] = {
        "values": ["mcaml:launcher/main"]}
    d["data/minecraft/tags/dialog/quick_actions.json"] = {
        "values": ["mcaml:launcher/main"]}
    return d
