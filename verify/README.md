# verify/ — formal equivalence checking for `.mcfunction` output

A Lean 4 model of the `.mcfunction` commands MCaml emits, plus a checker that
proves (or refutes) that a candidate implementation of a function is
observably equivalent to the compiler's reference output. This is stage 0/1
of the LLM-superoptimizer plan: the candidate can come from anywhere (a human,
an LLM); acceptance only ever comes from a kernel-checked Lean proof.

## Build

```
cd verify
~/.elan/bin/lake build            # library Mcf + executable mcverify
```

Toolchain: Lean 4.36.0 (pinned in `lean-toolchain`), no Mathlib.

## Use

Compile the reference WITHOUT the tick passes (the model has no `schedule`):

```
MCAML_NO_TICK_SPLIT=1 MCAML_NO_TICK_GUARD=1 ./mcaml -o /tmp/ref < prog.mcaml
```

Put the candidate's file(s) in another directory (it overlays the reference
directory, so a candidate may replace just one function), then:

```
python3 verify/mcequiv.py check /tmp/ref /tmp/cand FN        # JSON verdict
python3 verify/mcequiv.py cases                              # hand-written suite
python3 verify/diff_sim.py /tmp/ref                          # Lean model vs sim.py
```

Verdicts: `proved`, `refuted` (counterexample confirmed by running both
sides), `unconfirmed` (solver counterexample that concrete execution does not
reproduce: a modelling problem, never a rejection), `timeout` (escalate),
`effects_mismatch`, `unsupported`, `error`.

## What is proved

`mcverify gen` writes a Lean file whose final theorem is

```lean
theorem verified : Verified refFiles candFiles "FN"
```

where `refFiles`/`candFiles` are the literal texts of every file each side
reaches. `Verified` (Mcf/Equiv.lean) says: parsing+resolving those texts
yields ASTs `ref`, `cand` and a shared slot table such that for every
initial scoreboard state satisfying the precondition,

* every **observable** slot ends with the same value, and
* the **effect log** (`say …`, literal storage writes) is identical: same
  texts, same order, equivalent path conditions.

Observable = every slot either side mentions except the scratch set
`$r<N>`, `$arr_result`, `$arr_set_val`, `$fmul_t`, `$code`, `$apply_arg_*`
(dead at function exit by MCaml's runtime conventions). `param_N` is
observable (conservative). Precondition: `$c256 = 256`.

### How the proof is found (Mcf/SymExec.lean)

`mc_symexec` executes both programs one command at a time and `generalize`s
every new slot value into a fresh variable with its defining equation
(SSA form). `bv_decide` then decides the resulting bit-vector problem and
either produces a certificate-checked proof or a counterexample. Unfolding
everything with one `simp` call instead was exponential (guarded writes
duplicate terms): 25 commands exhausted memory; step-wise it takes ~1 s.

### Trusted base

* the Lean kernel;
* `Mcf/Sem.lean` — the semantics, checked against the decompiled server
  (see "Validation against the decompiled server");
* `Mcf/Parse.lean` + `native_decide`: the generated file checks
  `resolvePair refFiles candFiles FN = .ok (ref, cand, names)` with
  `native_decide`, which trusts Lean's compiler (`#print axioms verified`
  lists the `native_decide` axioms). Replacing it with kernel `decide` is a
  possible hardening step.

Not trusted: `Mcf/Print.lean`, `mcverify`'s generator, `mcequiv.py`,
`mc_symexec` (all of their output is re-checked).

## Stage-1 subset

`scoreboard players set/add/remove/get/operation` (all operators incl.
`><`), `execute` with `if|unless score … matches <range>`,
`if|unless score A <cmp> B`, `store result|success score`, `run`;
`return <n>`, `return run <cmd>`; `function mcaml:<f>` (inlined; recursion
rejected); `say`; literal storage writes as opaque effects. Only the `vars`
objective.

Precondition beyond `$c256`: every slot is SET on entry (vanilla treats an
unset score differently in conditions; see the validation table).

Not yet: storage reads (`data get`, frame save/restore helpers), macros
(`$…` lines, `with storage`), recursion/loops, `schedule`. On the four main
test suites ~84 of ~460 functions fall inside the subset; calls through
`_callN` save/restore helpers and the array macro getters are the next
coverage targets.

## Validation against the decompiled server

Minecraft 26.3 (Sep 2026) ships unobfuscated. The semantics in
`Mcf/Sem.lean` were checked line-by-line against its server jar decompiled
with Vineflower 1.12.0 (the jar and decompiled sources are NOT in the repo:
Minecraft's EULA forbids redistributing them; see "Reproducing" below).

| Behaviour | Server source (26.3, Mojang names) | Model |
|---|---|---|
| `+= -= *=` wrap; `<` `>` are `Math.min/max`; `><` swaps | `commands.arguments.OperationArgument.getSimpleOperation` / `getOperation` | `applyOp`, `.op d .swap k` |
| `/=` is `Mth.floorDiv` = `Math.floorDiv` | `OperationArgument`, `util.Mth.floorDiv` | `fdiv` |
| `%=` is `Mth.positiveModulo` = `Math.floorMod` | `OperationArgument`, `util.Mth.positiveModulo(int,int)` | `fmod` (`bvsmod`) |
| `/=` or `%=` by zero **throws** `arguments.operation.div0` before writing: target unchanged, so MCaml's `d = a; d /= b` gives `a / 0 = a` | `OperationArgument` (`ERROR_DIVIDE_BY_ZERO`) | `.op` with `divLike` |
| Command result = `CommandResponseTracker.totalValue` = the target's new value (set/add/remove/operation); never throws on 0 for these (no `onZero` handler) | `server.commands.ScoreboardCommand.{setScore,addScore,removeScore,performOperation}`, `CommandResponseTracker.sendFeedback` | result field of `step` |
| `store result/success` writes `result` / `success ? 1 : 0` via the command callback | `server.commands.ExecuteCommand.storeValue` | `applyStores` |
| A failing INTERMEDIATE `if/unless` yields no sources: nothing runs and **no store fires** (target keeps its value) | `commands.execution.tasks.BuildContexts.execute` | `fired` flag |
| A final command that throws reports `(false, 0)` to the callback; a terminal `if score` passes with result 1, else throws | Brigadier `ContextChain.runExecutable`; `ExecuteCommand.addConditional` | `.exec subs none` |
| `return run X`, once reached, discards the frame BEFORE `X` runs (the function returns even if `X` fails); a skipped `return run` (earlier condition false) does nothing | `server.commands.ReturnCommand$ReturnFromCommandCustomModifier` | `.retRun` |
| `execute if/unless score` on an UNSET score is false (so `unless` passes); `operation`/`add` create unset scores as 0; `scoreboard players get` on unset throws | `ExecuteCommand.checkScore`, `ScoreboardCommand.getScore`, `Scoreboard.getOrCreatePlayerScore` | NOT modelled: precondition "every slot set on entry" |

Still to confirm by running a server (not just reading): nothing in the table
is contradicted by the in-game measurements so far (floor `/=` `%=`,
2026-07-07). A headless dedicated server driven over its console would turn
the table into an automated differential test.

### Reproducing

Java 25+ (`brew install openjdk`), then: fetch the 26.3 server jar from
Mojang's version manifest (verify its SHA-1), extract the inner jar
`META-INF/versions/26.3/server-26.3.jar`, and decompile the classes above
with `java -jar vineflower.jar -e=<inner jar> <class dir> <out dir>`.
Brigadier is bundled under `META-INF/libraries/com/mojang/brigadier/`.

## sim.py bugs found and fixed (2026-12-07)

`diff_sim.py` found six places where sim.py disagreed with the Lean model;
the decompiled server sided with the model every time, and sim.py was fixed
to match (`tests/sim_regress/semantics.mcfunction` pins all six; the canary's
11 suites still pass). Items 4 and 5 could affect real programs; the rest
were latent for current codegen but matter for hand-written / LLM candidates.

1. A terminal `execute … if score X vars matches N` (no `run`) was not
   parsed: the condition was dropped, so `store success` always recorded 1.
2. Bounded `matches a..b` was always false.
3. `store result` of a terminal `if score` condition stored 0 (vanilla: 1).
4. **Division / modulo by zero** wrote 0; vanilla throws and leaves the
   target unchanged, so MCaml's `a / 0` and `a % 0` evaluate to `a`.
   (`const_fold` already declines these folds, so compiled code was fine.)
5. A store gated by a failing INTERMEDIATE condition stored 0; vanilla
   fires no store at all.
6. `><` (swap) was unsupported.

sim.py now also models UNSET scores (conditions on them are false, `get`
throws, `operation` creates both operands as 0) and lets a failing command
continue with the next line, as vanilla does. The Lean model still assumes
every slot is set on entry, so `diff_sim.py` initializes all slots.

## Ground truth: headless vanilla server (`server/`, `diff_server.py`)

A real dedicated 26.3 server (no client, no rendering) runs the same files,
so the semantics are checked against the actual engine, not just its source.
EULA accepted by the repository owner (explicit permission, 2026-12-08).

```
python3 verify/server/mcserver.py start            # ~5 s; reused if running
python3 verify/diff_server.py functions BUILD_DIR  # server / sim.py / Lean, per function
python3 verify/diff_server.py suite BUILD_DIR --init __globals_init --entry run_all
python3 verify/diff_server.py canary BUILD_ROOT    # every canary entry point
python3 verify/diff_server.py ticks BUILD_DIR --start FN --until SLOT=VAL ...
python3 verify/diff_server.py chain-cases          # maxCommandChainLength costs
python3 verify/diff_server.py chain BUILD_DIR --entry FN [--init FN ...] [--set SLOT=VAL ...]
python3 verify/server/mcserver.py stop
```

Runtime files (jar, world, logs) live in `verify/.mcserver/` (git-ignored).
Config: flat world, RCON on 127.0.0.1 with a random password and ports,
ticks frozen between tests, `pause-when-empty-seconds=0` (otherwise an
empty server stops ticking after 60 s and `schedule` never fires),
`max_command_sequence_length` raised. Each test starts from the state
`sim.World()` and the packer's `init.mcfunction` give: no scores except
`$c256 = 256`, empty `mcaml:*` storage.

Measured on this machine: startup ~5 s; ~0.25 ms per RCON command; idle
CPU ~0.3 %; ~1 GB heap reserved; 126 MB on disk.

RCON quirk (decompiled `RconClient`): vanilla reads ONE packet per
1460-byte socket read and drops the connection otherwise, so requests are
never pipelined; long responses arrive in 4096-char chunks.

Results (2026-12-08):

* `functions`: tests/ops + tests/sim_regress (40 trials each) and the 84
  stage-1 functions of four compiled suites (10 trials each): server,
  sim.py and the Lean model agree everywhere, including every row of the
  validation table above.
* `suite`: the whole main test suite on the real server: 66/66 checks pass,
  all 60 final scores and every `say` line identical to sim.py.
* `canary`: 27 entry points across the 11 canary suites (storage, macros,
  recursion, closures, partial application, regression cases): identical.
* `ticks`: both cross-tick loops complete on the real scheduler with the
  expected results: `stress_loop` in 9 ticks ($ret 16392449), `async_sum`
  in 23 ticks ($ret 1800030000, exit branch ran once).
* `chain-cases` / `chain` (maxCommandChainLength): the sim's
  one-count-per-line model was wrong. Vanilla charges 1 per function
  invocation, 1 per execute subcommand (even after a failed condition)
  and 1 per reached terminal command (`return <n>` free); sim.py now
  models this and agrees with the server on all 30 cases in
  `tests/chain_cost/` and on every compiled entry point tried (test_all
  `driver(10)` 6786 commands, graph `bfs_step` 67653). Details:
  tools/MANUAL_TEST.md step 8.
* `semantics` (2026-12-08): 177 hand-written cases in
  `tests/sim_semantics/` (290 runs at 0/1/3 summoned markers) pin entity
  fan-out (`execute as/at/positioned as/…`, `if entity`, selectors,
  `summon`/`kill`/`tag`, per-fork stores and chain costs), NBT-path
  edge cases (out-of-range and negative indices, missing keys, `data
  get` scale/size, create-on-write, "nothing changed" failures, `set
  from`) and call results (`return N`/`fail`/`run`, stores of calls,
  failed macro calls costing 0). sim.py was fixed to match all of them;
  `tests/oob_arrays.mcaml` checks MCaml's own out-of-range array code.
  A server-vs-sim sweep of every function of every repo program (952
  default, 1237 `MCAML_O0`, 1988 `MCAML_OUTLINE_ARMS` builds) and of
  fuzzer-generated programs, and 400 random command mixes (scoreboard,
  execute chains, storage paths, macro calls, selectors; storage dumped
  into scores) found three more, now fixed and pinned (`t_x_*`,
  `t_f_macro_neg_add`, `t_f_invalid_file`, `t_f_missing_*`): a `store`
  after another subcommand was ignored; a macro line that no longer
  parses after substitution (`scoreboard players add … -1`) makes the
  whole call fail; calling a missing function crashed the sim (vanilla:
  the call fails, costs nothing).
* int32 wrap: `tests/int32_wrap.mcaml` (`suite … --entry wrap_check`)
  returns 0 on the server, default and `MCAML_O0=1` builds.
* Load-time rules the models did not have: a single invalid line makes
  vanilla reject the WHOLE function file (it then silently does not
  exist). Found: `add`/`remove` amounts must be >= 0 (the Lean parser now
  rejects negatives; codegen only emits non-negative amounts).
* **Packer broken on 1.21.11+ (FIXED 2026-12-08)**: its `init.mcfunction`
  used `gamerule maxCommandChainLength`, renamed to
  `max_command_sequence_length` in 1.21.11; the line failed to parse, so
  `init` and the `#minecraft:load` tag failed to load (no `vars`
  objective, no `$c256`). The packer now uses the new name and an overlay
  for formats <= 93 with the old one (see tools/README.md).

### Packed datapacks across versions (`packed` mode)

`diff_server.py --mc <version> packed <build root>` packages every canary
build with `tools/pack_datapack.py`, loads it into a real server, and
checks: no load errors; the load tag ran (objective, `$c256`, chain-length
rule = 10000000 under that version's name); every canary entry point
matches sim.py, after a paused run has resumed on real game ticks; both
cross-tick loops and the graph-viz animations finish. `--zip` packs a
.zip; `--env K=V …` compiles the suites with extra variables instead of
taking a build root (small `MCAML_TICK_COMMANDS` forces pauses).
`MCVERIFY_PACKER=<path>` tests another packer script. The nested layout's
results (2026-12-28) are in tools/MANUAL_TEST.md step 9. Results for the
packer (2026-12-08):

| Version (data format) | old packer | fixed packer |
|---|---|---|
| 26.3 (121) | init fails to load | 31/31 |
| 1.21.11 (94) | init fails to load | 31/31 |
| 1.21.10 (88) | 31/31 | 31/31 |
| 1.21.4 (61) | not run | 31/31 |

## Results so far

* `mcequiv.py cases`: 17/17 as expected. Proved: relu as `max(0,x)` (2
  commands vs 5), `classify3` as `matches` ranges (4 vs 11), `x%2 =
  x-(x/2)*2` under floor semantics, `$c256` precondition, hand-inlined call,
  early `return run`, a gated store as one chain vs nested `run execute`.
  Refuted with concrete witnesses: `classify3` off-by-one at 10, `x % -2` at
  -1, wrong relu at -1, swapped `say` order, a candidate assuming `a/0 = 0`,
  a store whose gate was dropped.
* `diff_sim.py`: 84 compiled functions × 40 trials and the operator edge-case
  files in `tests/ops/` and `tests/sim_regress/` agree with sim.py.
* Stage-3 case: `a % b = a - (a/b)*b` holds for ALL `b` under the real
  semantics (at `b = 0` both sides leave `a`; the earlier "counterexample
  b = 0" came from the old, wrong div-by-zero model), but symbolic
  multiply/divide exceeds `bv_decide`'s budget even at 300 s: it needs a
  lemma, not brute force.
