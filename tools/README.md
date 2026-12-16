# MCaml datapack tooling

This directory holds the host-side scripts that wrap MCaml's compiler
output into a loadable Minecraft datapack. See
`~/.claude/plans/mcaml-datapack-packaging.md` for the design.

## Build a datapack

Two-step flow (Stage 5/6 of the plan; the OCaml side has no
`--datapack` flag in v1):

```sh
# 1. compile to a flat directory of .mcfunction files
./mcaml -o build/ < scripts/tests/test_full_chain.mcaml

# 2. wrap the directory into a real datapack
python3 tools/pack_datapack.py \
    --input build/ \
    --name mcaml_test \
    --output dist/mcaml_test/        # or dist/mcaml_test.zip
```

The packager copies every `*.mcfunction` from `--input` into
`data/mcaml/function/` and synthesizes:

- `pack.mcmeta` — data formats 48 (1.21) through 121 (26.3), written in
  both metadata styles (`pack_format`/`supported_formats` for 1.21.8 and
  older, `min_format`/`max_format` for 1.21.9+). 48 is the floor because
  the pack uses the singular `data/mcaml/function/` folder that 1.21
  introduced.
- `data/mcaml/function/init.mcfunction` — registers the `vars`
  scoreboard objective, zeroes the `mcaml:stk frames` and
  `mcaml:tmp args` storage roots, and raises the command-chain game rule
  to 10000000 (override with `--chain-length N`; `--chain-length 0`
  leaves the game rule alone). The rule was renamed in 1.21.11:
  `maxCommandChainLength` (1.21.10 and older) became
  `max_command_sequence_length`, and a function file with one line that
  doesn't parse fails to load entirely. So the base `init` uses the new
  name and a pack **overlay**, `mcaml_legacy_gamerules/` (applied only
  for formats up to 93), replaces it with an `init` using the old name.
  Tested on real 1.21.4, 1.21.10, 1.21.11 and 26.3 servers:
  `python3 verify/diff_server.py --mc <version> packed <build root>`.
  Raising the rule is load-bearing, not belt-and-braces: vanilla counts
  **every** command in a function chain against the limit, including
  `execute if/unless` lines whose conditions fail, and MCaml's
  guard-chain codegen means a compiled if/match dispatch always runs
  its full command count regardless of which arm is taken. One
  scheduled step of a nontrivial program can therefore exceed the
  65536 default and silently stop mid-chain — the graph-viz demo's
  bfs/dijkstra froze exactly this way on 1.21.4 (`sim.py` counts only
  taken commands and never sees it).
- `data/minecraft/tags/function/load.json` — wires `mcaml:init` to
  `#minecraft:load` so the runtime is set up at world load.

The compiler refuses any program that defines a top-level function
named `init` so user code can't clobber the synthesized loader.

## Entrypoint convention (chat-driven invocation)

Once the datapack is dropped into a save's `datapacks/` directory and
`/reload`'d, every compiled top-level function is callable from chat as
`mcaml:<function_name>`. The runtime uses fixed scoreboard slots for
parameters and the return value:

| slot      | objective | role                                |
|-----------|-----------|-------------------------------------|
| `param_0` | `vars`    | first scalar argument               |
| `param_1` | `vars`    | second scalar argument              |
| `param_N` | `vars`    | Nth scalar argument                 |
| `$ret`    | `vars`    | scalar return value                 |

To call `fun add(a: int, b: int): int = a + b` with `a=7`, `b=5`:

```
/scoreboard players set param_0 vars 7
/scoreboard players set param_1 vars 5
/function mcaml:add
/scoreboard players get $ret vars
```

The last command prints the return value to chat.

`unit`-returning functions still write `$ret` (the codegen treats unit
as `0`); you can ignore it. `cmd!` strings — including `say` — execute
in-line, so output lands in chat as the function runs.

### Worked example: `test_full_chain.mcaml`

This program is parameterless: `main_test()` builds two length-4 arrays
inline and calls `dot`. The chat sequence is just:

```
/function mcaml:main_test
/scoreboard players get $ret vars
```

Expected: `$ret = 70` (`1*5 + 2*6 + 3*7 + 4*8`). Cross-check against
`/tmp/mcaml_out/sim.py` for the same source — both runtimes must
agree.

### Array-taking entrypoints

Currently impossible. Arrays are not first-class runtime values in
M1/M2: a `let a = [| ... |]` binds `a` to a compile-time storage ID,
and arrays can't cross function boundaries from the chat side. Once
microGPT lands and we need real array I/O, we'll add a per-entrypoint
wrapper file that writes the input to `storage mcaml:heap <aid>`,
calls the function, and reads back from the result aid. Out of scope
for v1.

## In-game launcher (`--launcher`)

Setting `param_N` by hand works, but `--launcher` adds a player-facing
front end to any build:

```sh
./mcaml scripts/tests/test_all.mcaml -o build/
python3 tools/pack_datapack.py --input build/ --name mcaml_test \
    --output dist/mcaml_test.zip --launcher
```

It is generated from `build/manifest.json`, which every compile writes
next to the `.mcfunction` files: the program's top-level functions with
source parameter names and types, plus every function that may be
`schedule`d (so the launcher can tell a finished run from one that
continues on later ticks, and stop it). In the world:

- **Chat menu, no op needed.** `/trigger mcaml` prints a clickable menu:
  each function with int/bool/float parameters gets **[Run]** and
  **[set x]** buttons (`[set n]` pre-fills `/trigger mcaml.a0 set ` for
  you to finish), plus **[Stop]** (cancel everything still scheduled),
  **[Restart]** (stop, re-run `init` and `__globals_init`, run the last
  call again), **[Run book]**, **[Run lectern]** and **[Use lectern]**.
  Results print to chat: `fib(20) = 6765`, `true`/`false` for bool,
  `6.2500` for float. A run that yields to later ticks reports "still
  running"; opening the menu again shows whether it has finished. Its
  `$ret` is not available (SPEC §20), so return a long-running result
  through a ref, as `demo_classifier` does.
- **Books.** Write `fib 20` on the first page of a book and quill (or a
  signed book). **[Run book]** uses the one in your hand, else one in
  your inventory. For a lectern, look at it and click **[Use lectern]**
  once, then **[Run lectern]**. Spaces, newlines, commas and parentheses
  all separate values, so `sum_to(10, 0)` works too. Values are ints,
  `true`/`false` for bool, and whole numbers for float. Mistakes get a
  chat message (`n: expected an int, got x`, `fib needs 1 value: …`,
  `no program called …`), and nothing runs.
- **Dialog form (1.21.6+).** Pause menu → *MCaml*, the quick-actions key,
  or **[Form]** in the chat menu: one button per program and a form with a
  field per parameter. The form submits through `/function`, so it needs
  op (or cheats in single player). Programs without parameters run from
  their button through `/trigger` and need no op.

`--launcher-entries fib,driver` offers only those functions, in that
order. `--no-dialogs` leaves the form out. The launcher lives in
`mcaml:__ui/…` functions, `mcaml:launcher/…` dialogs, the `mcaml` and
`mcaml.a<k>` trigger objectives, `$ui_*` holders in `vars` and
`storage mcaml:ui`. A build that has a function named `__ui` is refused.
It runs each call from the tick function as the player, so `@s` in a
`cmd!` command is the player who clicked.

Version handling: 1.21.5 changed chat components to SNBT with
`click_event`, and 26.3 silently ignores the old `clickEvent` form. So the
base pack uses the new form, and an overlay (`mcaml_ui_legacy_text/`,
formats ≤ 70) carries the old one. Before 1.21.5, values in a book must
be separated by spaces, commas or parentheses, not newlines. Dialogs
exist from 1.21.6. One malformed dialog keeps the whole world from
loading, so they sit in an overlay (`mcaml_ui_dialogs/`, formats 80–121)
limited to versions they were loaded on. `verify/launcher_server.py`
checks all of this on real 1.21.4, 1.21.5, 1.21.6, 1.21.11 and 26.3
servers (no player needed: a marker entity stands in), and
`tools/test_launcher.py` covers the offline parts in `verify_canary.py`.
What needs a real player (the chat rendering, a book in your
inventory, the form) is step 10 of `tools/MANUAL_TEST.md`.

## REPL (sim backend)

`python3 tools/repl.py [--include lib/math.mcaml]` evaluates MCaml
expressions without leaving the terminal: definitions (`fun`, `val`,
`type`, `include`) accumulate, every other input is compiled as the body
of a temporary entry function and run in `sim/sim.py`.

```
mcaml> fun sq(x: int): int = x * x
defined fun sq
mcaml> sq(7) + 1
- : int = 50
mcaml> cmd! "say hi"; sq(3) > 5
[say] hi
- : bool = true
mcaml> sq(true)
<input 4>:1:1: Type Error: App sq: arg type mismatch (cannot unify bool with int)
```

`:load FILE`, `:defs`, `:reset`, `:type EXPR`, `:help`, `:quit`.
int/bool/float results print as values, unit prints nothing, heap values
(lists, tuples, records, ADTs) print their type only. Runaway
expressions stop at the chain limit (`--chain-limit N`, default the
packer's 10,000,000) or after `--max-ticks` (default 100) replayed
`schedule` ticks. Each evaluation starts from a fresh world. Scripted
use: `python3 tools/repl.py < session.txt` (no prompts when stdin is not
a terminal).

## Graph algorithm visualization demo

An animated in-world demo of six graph algorithms (BFS, DFS, Dijkstra,
Prim, Kruskal, Edmonds-Karp max-flow/min-cut). Two graphs are built out
of wool node pads, concrete edge lines, and `text_display` weight
labels; each algorithm recolors blocks one logical step per second
so you can watch it work. Assumes any flat area (the spawn function
fills its own platform at Y=57, the ground-surface level of the
Redstone Ready superflat preset, whose player spawn is (0, 58, 0)).

Sources: `scripts/demos/graph_world.mcaml` is GENERATED by
`tools/gen_graph_viz.py` (layouts, palette, and coordinates all live in
the generator — rerun it after any layout change); the algorithms are
hand-written in `scripts/demos/graph_algos.mcaml`. Offline verification:
`tools/sim_check_graph.py` (also wired into `verify_canary.py`).

Build and pack:

```sh
python3 tools/gen_graph_viz.py        # only after editing the generator
cat scripts/demos/graph_world.mcaml scripts/demos/graph_algos.mcaml | ./mcaml -o build_graph
python3 tools/sim_check_graph.py build_graph
python3 tools/pack_datapack.py --input build_graph --name mcaml_graph \
    --output dist/mcaml_graph.zip
```

In-game (drop the zip into the save's `datapacks/`, then):

```
/reload
/function mcaml:graph_spawn       # build both graphs at spawn (y=58 surface)
/function mcaml:bfs_start         # frontier wave from node 0
/function mcaml:dfs_start         # probing walk with backtracking
/function mcaml:dijkstra_start    # settles nodes, lime tree at the end
/function mcaml:prim_start        # MST grown from node 0 (weight 135)
/function mcaml:kruskal_start     # global cheapest-edge MST, red = rejected
/function mcaml:ek_start          # max flow S->T; ends painting the min cut
/function mcaml:graph_despawn     # remove everything
```

Each `<algo>_start` resets the colors and state itself, so runs can be
repeated or interleaved freely; starting a new algorithm cancels a
running one (its next scheduled step sees a foreign token in `st[15]`
and does nothing). Progress/state readable from chat:
`$graph_done` (1 when finished) and, after `ek_start`, `$graph_flow`
(the max-flow value, expected 40) via
`/scoreboard players get <slot> vars`.

Colors: white = idle, yellow = frontier/path, orange = current /
considering, lime = visited/accepted, red = rejected/min-cut,
purple = saturated flow edge, light blue / pink = min-cut sides,
blue/red pads = flow source/sink. The step delay is the literal
`20t`/`40t` in the `schedule` strings in `scripts/demos/graph_algos.mcaml`.
Graph size and layout are generator-only changes (`tools/gen_graph_viz.py`
emits the `gsz` size table the algorithms read their loop bounds from).

Note: the sim validates the algorithms and the recolor command stream
(`World.viz`), but Minecraft itself is the only parser of the command
strings — after changing block ids or `text_display` NBT in the
generator, do one manual `/reload` pass per `tools/MANUAL_TEST.md`.
