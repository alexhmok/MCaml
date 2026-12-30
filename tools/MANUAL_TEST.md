# Manual datapack test procedure

A 5-minute checklist for verifying that an MCaml-compiled datapack
loads in real Minecraft and produces the same `$ret` value as the
simulator (`sim/sim.py`). Use this whenever a compiler change touches
codegen, the runtime conventions, or `tools/pack_datapack.py`.

This is the gate that catches what `sim.py` cannot:

- Macro expansion (`function … with storage`, `$(key)` substitution)
  edge cases — Minecraft's parser is the source of truth.
- `pack_format` mismatches — silent at compile time, fatal at load.
- Storage type coercion — `sim.py` is loosely typed; the real runtime
  distinguishes int/long/string and may reject NBT we get away with.
- Command-length and per-tick execution caps for very long unrolled
  bodies.

## Pre-reqs

- Minecraft Java Edition 1.21 or later (data formats 48-121, tested
  through 26.3; see tools/README.md).
- A creative-mode test world. A fresh flat world is fine; the test
  suites don't touch blocks or entities. (Exception: the graph
  visualization demo — `mcaml_graph`, see tools/README.md — builds
  block structures around 0,58,0 and summons tagged `text_display`
  entities; `/function mcaml:graph_despawn` removes everything.)
- `mcaml` built from the project root per CLAUDE.md.

## Procedure

1. **Compile a known-good test program.**

   ```sh
   cd /Users/alexmok/MCaml
   ./mcaml -o build/ < scripts/tests/test_full_chain.mcaml
   ```

   `build/` should now contain a flat directory of `.mcfunction`
   files. No `init.mcfunction` — the compiler refuses any user
   program that defines a top-level `init` so the slot stays free for
   the packager.

2. **Pack into the save's `datapacks/` directory.** Use the directory
   form (not `.zip`) so `/reload` picks up edits without re-copying.

   - macOS:
     ```sh
     python3 tools/pack_datapack.py --input build/ --name mcaml_test \
         --output ~/Library/Application\ Support/minecraft/saves/<world>/datapacks/mcaml_test/
     ```
   - Linux:
     ```sh
     python3 tools/pack_datapack.py --input build/ --name mcaml_test \
         --output ~/.minecraft/saves/<world>/datapacks/mcaml_test/
     ```
   - Windows (PowerShell):
     ```powershell
     python tools\pack_datapack.py --input build\ --name mcaml_test `
         --output "$env:APPDATA\.minecraft\saves\<world>\datapacks\mcaml_test\"
     ```

   Replace `<world>` with the test-world folder name.

3. **Reload the datapack.** In the world, run:

   ```
   /reload
   ```

   No errors should appear in chat. If the pack failed to load,
   Minecraft prints the reason here — most commonly a `pack_format`
   mismatch or a malformed JSON file.

4. **Confirm `init` ran.** The `#minecraft:load` tag should have
   already fired `mcaml:init`:

   ```
   /scoreboard objectives list
   ```

   The output must include `vars`. If it doesn't, `init.mcfunction`
   didn't run — check `data/minecraft/tags/function/load.json` in the
   packed datapack. Also confirm the chain limit was raised:

   ```
   /gamerule max_command_sequence_length      (1.21.11 and later)
   /gamerule maxCommandChainLength            (1.21.10 and older)
   ```

   should print 10000000 (the packer default), not 65536. At the
   vanilla 65536, long-running steps can stop silently mid-chain
   ("Command execution stopped due to limit" appears only in the
   server log, not chat) and any `schedule`-driven animation freezes.

5. **Run the entrypoint.** For `test_full_chain.mcaml` (parameterless):

   ```
   /function mcaml:main_test
   /scoreboard players get $ret vars
   ```

   For a function with scalar parameters (e.g. `fun add(a, b)`), set
   `param_N` first per the convention in `tools/README.md`:

   ```
   /scoreboard players set param_0 vars 7
   /scoreboard players set param_1 vars 5
   /function mcaml:add
   /scoreboard players get $ret vars
   ```

6. **Compare against the simulator.** `sim/sim.py` is a library, not
   a CLI. For the standard test programs, the checked-in expectation
   lives in the matching harness under `/tmp/mcaml_out/` (e.g.
   `test_adts.py`, `test_cons.py`, `test_regions.py`) — run it and
   the in-game `$ret` must match the harness's `want` values:

   ```sh
   python3 /tmp/mcaml_out/test_adts.py
   ```

   (The harnesses are uncommitted by convention; if `/tmp` was
   cleared, regenerate them per DYNMEM_PLAN §2 before comparing.)

   For an ad-hoc program with no harness, drive the sim directly on
   the same `build/` directory you packed:

   ```sh
   python3 - <<'EOF'
   import sys; sys.path.insert(0, "/Users/alexmok/MCaml/sim")
   import sim
   sim.DIR = "/Users/alexmok/MCaml/build"   # the compiled -o dir
   w = sim.World()
   w.storage["mcaml:objpool"]  = {"cells": []}
   w.storage["mcaml:scratch"]  = {"cells": []}
   w.storage["mcaml:permheap"] = {"cells": []}
   w.storage["mcaml:region_tmp"] = {"objpool": [], "scratch": []}
   for s in ("$objpool_next", "$scratch_next", "$permheap_next"):
       w.scores[s] = 0
   sim.run_function(w, "main_test")          # the entry point name
   print("$ret =", w.scores.get("$ret"))
   EOF
   ```

   (The storage/counter seeding mirrors what `mcaml:init` does at
   datapack load — §§4.3/4.5 of DYNMEM_PLAN.md.)

   The two `$ret` values must agree. For `test_full_chain.mcaml` the
   expected value is **70** (`1*5 + 2*6 + 3*7 + 4*8`).

7. **A/B an optimizer toggle.** Recompile with one of the M4 flags
   off, repack, `/reload`, re-check `$ret`. The result must be
   identical — this is the correctness gate for the optimizer toggles
   in a real runtime.

   ```sh
   MCAML_NO_LICM=1 ./mcaml -o build/ < scripts/tests/test_full_chain.mcaml
   python3 tools/pack_datapack.py --input build/ --name mcaml_test \
       --output <save>/datapacks/mcaml_test/
   ```

   In-game: `/reload`, then `/function mcaml:main_test`,
   `/scoreboard players get $ret vars`. Still `70`.

   Repeat for `MCAML_NO_UNROLL=1`, `MCAML_NO_SROA=1`, `MCAML_NO_SR=1`,
   and `MCAML_NO_INLINE=1` whenever you're verifying a change to the
   corresponding pass.

8. **Calibrate the sim's chain-length model** (do once per MC version).
   **Done on a headless vanilla 26.3 server, 2026-12-08** (automated —
   no game client needed; see `verify/README.md` for the server):

   ```
   python3 verify/server/mcserver.py start
   python3 verify/diff_server.py chain-cases            # per-form costs
   python3 verify/diff_server.py chain BUILD --entry driver --set param_0=10
   python3 verify/diff_server.py chain BUILD_GRAPH \
       --init __globals_init graph_spawn bfs_start --entry bfs_step
   python3 verify/server/mcserver.py stop
   ```

   `chain-cases` runs every `verify/tests/chain_cost/c_*.mcfunction`
   (each declares `# cost: N`) at limit N and N+1; `chain` takes sim.py's
   count N for a compiled entry point and checks that the server uses
   exactly N commands: at limit N the run completes (all scores and `say`
   lines as an unlimited run) and the log says "Command execution stopped
   due to limit"; at N+1 there is no such line; at N-1 it is cut off.
   (Vanilla prints the line whenever the quota reaches 0, even on the
   last command, so "used exactly N" = message at N, none at N+1.)

   **Measured model** (now sim.py's; table pinned by the chain_cost cases):

   | Charged | Cost |
   |---|---|
   | each function invocation (the top-level `/function`, a scheduled function firing, every `function` call incl. `with storage`, as an execute or `return run` terminal) | 1 |
   | the `function` line itself | 0 |
   | each execute subcommand (`if`, `unless`, `store …`) of the flattened chain (nested `run execute …` included) — **also those after an earlier condition failed** | 1 |
   | the terminal command, if every gate passed (incl. a terminal `if` condition and a command that fails, e.g. `/=` by 0) | 1 |
   | `return <n>` | 0 |
   | `run` / `return run` wrappers; `#` comment lines | 0 |
   | a macro (`$`) line | as its expansion |

   So `execute if A unless B run cmd` costs 3 when A and B pass and 2
   when either fails (the sim used to charge 1 per line). The quota is
   per top-level run: each RCON/chat `/function` and each scheduled
   function firing gets a fresh one (two functions scheduled for the
   same tick each get the full limit). Before every command, even a free
   one, vanilla checks the quota; once used up the rest of the chain is
   dropped silently (a dropped `return 7` even leaves an `execute store …
   run function` without a result). Subcommands have no side effects, so
   the world is the state after the last complete command.

   Results: all 30 chain_cost cases match; `test_all` `driver(10)` uses
   6786 (same with `MCAML_DEBUG_INFO=1` markers: `#` lines are free),
   7592 at `MCAML_O0=1`, 4918 with `MCAML_OUTLINE_ARMS=1`; `feature_tour`
   `tour` 1325; graph `graph_spawn` 306 — sim.py agrees on every one.
   **graph-viz `bfs_step` discrepancy explained:** its first step uses
   67653 commands on the server (> 65536, hence the July freeze at the
   vanilla default) and the sim now counts 67653 too (`dijkstra_step`:
   70425). The old per-line model counted 6001: `viz_edge`'s dispatch is
   hundreds of two-condition guard lines, each costing 2–3, called from
   the 28-iteration edge scan. Entity selectors (`execute as @e…`, which
   fork per entity) are still not modelled.

   int32 wrap (TODO.md) — **confirmed** on the same server: `+= -= *=`
   and `add`/`remove` wrap two's-complement, `MIN_INT / -1 = MIN_INT`,
   `MIN_INT % -1 = 0`, floor `/` `%` on negatives; sim.py and
   `const_fold` agree (`verify/tests/int32_wrap.mcaml`, `wrap_check`
   returns 0 on the server, default and `MCAML_O0=1` builds).

   To re-check on a game client instead: `/gamerule
   max_command_sequence_length <N>` (`maxCommandChainLength` before
   1.21.11), set inputs, `/function mcaml:<entry>`, compare with N-1;
   restore the rule to 10000000 afterwards.

9. **Nested file layout (`MCAML_NESTED_FILES=1`).** Measured on headless
   vanilla servers on 2026-12-28 (26.3, 1.21.11, 1.21.6, 1.21.5, 1.21.4;
   data formats 121, 94, 80, 71, 61): no failures. To repeat it:

   ```
   MCAML_NESTED_FILES=1 MCAML_OUTLINE_ARMS=1 MCAML_CANARY_DIR=DIR \
       python3 tools/verify_canary.py
   python3 verify/diff_server.py packed DIR --zip        # and without --zip
   python3 verify/diff_server.py packed --zip --env MCAML_NESTED_FILES=1 \
       MCAML_OUTLINE_ARMS=1 MCAML_TICK_COMMANDS=2000 MCAML_TICK_BUDGET=100
   python3 verify/server/mcserver.py stop
   ```

   (`--mc 1.21.4` before `packed` picks another version; stop that one with
   `MCVERIFY_MC_VERSION=1.21.4`.) `packed` packs each canary build as a
   user would, loads it, runs its entry points to their end across real
   game ticks, compares scores and `say` lines with sim.py, and lists the
   kinds of nested path that ran.

   | Build (nested) | Pack | Versions | Entry points, of them paused | Failures |
   |---|---|---|---|---|
   | arms outlined | zip | all five | 101, 3 | 0 |
   | arms outlined | folder | 26.3 | 101, 3 | 0 |
   | arms, `MCAML_TICK_COMMANDS=2000 MCAML_TICK_BUDGET=100` | zip | all five | 93, 15 | 0 |
   | `MCAML_TICK_COMMANDS=60 MCAML_TICK_BUDGET=6` | zip | 26.3 | 90, 57 | 0 |
   | `MCAML_YIELD_UNWIND=0 MCAML_TICK_BUDGET=50 MCAML_LOOP_ITER_LIMIT=200` | zip | 26.3 | 91, 7 | 0 |

   (The last row's build option was removed on 2026-12-29.)

   That confirms, for vanilla:

   - functions in subfolders load and are callable by path, up to four
     folders deep (`mcaml:via_call_for/for18/body/cont1/s0`), including
     arm, call, closure, loop and `rt/` helpers;
   - a file and a folder of the same name coexist (`fib.mcfunction` next
     to `fib/`), in a folder pack and in a zip;
   - macro calls by path (`function mcaml:rt/arr3_get with storage
     mcaml:tmp args`, setters and pool getters too);
   - `schedule function mcaml:<path> 1t`: `rt/__resume`, and with
     `MCAML_YIELD_UNWIND=0` the yields and `cont<N>` chains;
     `test_full_chain` at `MCAML_O0=1 MCAML_TICK_BUDGET=12` ends with the
     same scores nested and flat, under both schedulers (26.3);
   - paused runs resume through nested records (`{k:"main/s0"}`) with the
     same `$ret` as an unpaused build, also when the server is stopped and
     restarted in the middle of the pause (26.3, one program);
   - a zip without directory entries loads;
   - the six graph-viz animations run to the end with the arrays and
     scores sim.py computes.

   **Not checked:** a game client or single-player world (a headless
   server has the same function loader and scheduler, but nobody typed
   `/function` in chat or looked at the animations; the blocks they place
   were not compared); versions between those listed; with the small
   budgets, the entry points that need over 3000 ticks (`packed` names
   them).

## Troubleshooting

- **`/reload` reports a pack error.** Inspect
  `<save>/datapacks/mcaml_test/pack.mcmeta` — it should match
  `tools/pack_datapack.py::pack_mcmeta()`. If you've edited
  the script, re-pack from a clean `build/`.
- **`$ret` reads as `0` or is missing.** Check
  `/scoreboard objectives list` for `vars`. If it's missing, `init`
  didn't run; verify `data/minecraft/tags/function/load.json`
  contains `{"values": ["mcaml:init"]}`.
- **`/function mcaml:<name>` says "Unknown function".** By default the
  compiler emits a flat function namespace; confirm the file is in
  `data/mcaml/function/<name>.mcfunction`. Under `MCAML_NESTED_FILES=1`
  helpers live in folders (`mcaml:fib/call1` is
  `data/mcaml/function/fib/call1.mcfunction`), but user entry points
  stay at the top level. The packager copies every `*.mcfunction`
  under `--input`, keeping subfolders, so a missing entry means the
  compiler didn't emit it.
- **Result diverges from `sim.py`.** This is the failure mode the
  manual test exists to catch. Capture the source, both `$ret`
  values, the optimizer flag set, and the Minecraft version, then
  report — it's almost certainly a real codegen bug.
