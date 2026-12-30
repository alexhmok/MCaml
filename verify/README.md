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

Compile the reference WITHOUT the tick passes (a tick-split continuation runs
on a later tick, which the model does not follow):

```
MCAML_NO_TICK_SPLIT=1 MCAML_NO_TICK_GUARD=1 ./mcaml -o /tmp/ref < prog.mcaml
```

Put the candidate's file(s) in another directory (it overlays the reference
directory, so a candidate may replace just one function), then:

```
python3 verify/mcequiv.py check /tmp/ref /tmp/cand FN        # JSON verdict
python3 verify/mcequiv.py cases                              # hand-written suite
python3 verify/diff_sim.py /tmp/ref [--depth N]            # Lean model vs sim.py
python3 verify/selfcheck.py BUILDS [--jobs N] [--mem MB]      # prove every function ≡ itself
```

To use proved rewrites in a real build, go through `accept.py`:

```
python3 verify/accept.py PROG.mcaml REWRITES_DIR -o OUT
```

It proves every replaced file, recompiles the program with
`MCAML_REWRITES=REWRITES_DIR` (the compiler swaps the files in BEFORE tick
splitting and the scheduler, so checkpoints and prices are computed from the
new code; a loop the rewrites add gets a checkpoint of its own), and then
compares that build with the ordinary one in sim.py, resumed ticks included.
The last step is a test on random arguments, not a proof: the scheduler is
outside the model. A rewrite may cost up to `--extra` (default 4) commands
more on some input, the price of a test in front of a shortcut, if it costs
less in all.

REWRITES_DIR may also hold NEW private files, named
`<generated file>__<name>`, that the replacements call. Example with
measurements: `scripts/demos/superopt/`.

### Hints: facts about callers, unrolling, closed forms

A rewrite of one file on its own must be right for every entry state. Bigger
rewrites need more, and say so in `#!` lines (comments to the game) at the
top of a new private file. Hints are NOT trusted: a wrong one makes the proof
fail.

| Line | Meaning |
|---|---|
| `#! like G` | this file stands for the reference's recursive function `G` |
| `#! given if score … matches …` | it relies on this when it is entered; proved at every call, its own recursive ones included |
| `#! unroll G K` | one call of it does what `G` does in 1 + K iterations |
| `#! decreases SCORE` | (closed forms) why `G` ends: `SCORE` gets smaller, as an unsigned number, at each of its calls |

`G.sum` is a closed form of the reference's loop `G`: `given` and
`decreases` lines and call-free commands with the same result as running
`G` to its end from a state where `given` holds. It is proved by induction
over the iterations, and lets the rewrite of a CALLER of `G` compute the
result without the loop. `G` itself stays as it is, for other callers.

`check` skips Lean when it can: if no file FN reaches differs between the two
sides, the verdict is `proved` with `"identical": true`; `proved`/`refuted`
verdicts are cached in `verify/.cache/`, keyed by a hash of the checker's
own sources and the bytes of every reachable file on both sides
(`"cached": true` on a hit). `--no-cache` turns both off; the case suite and
`selfcheck.py` never use them (they exist to exercise the checker).

`selfcheck.py` takes a directory of build directories (one per program, e.g.
from `verify/build_all.sh`) and proves each function equivalent to
itself: it exercises the parser, the model and the prover on real compiler
output. Lean takes a lot of memory per process (270 MB for a small function,
~4 GB at 1300 reachable lines, ~10 GB for `suite/run_all`), so checks are
gated by memory: each one's peak is estimated from the lines its function
reaches, checks start largest first while their estimates fit in `--mem`
(default 3/4 of physical memory), up to `--jobs` (default: CPU count) at
once, and one larger than `--mem` runs alone.

Verdicts:

| Verdict | Meaning |
|---|---|
| `proved` | the theorem below was checked by Lean and rests only on the expected axioms |
| `refuted` | a concrete state on which the two sides differ, confirmed by running both |
| `unsafe` | a side condition of `Mcf/Scan.lean` fails (below) |
| `unmeasured` | proved, but no sampled run gave a cost to compare |
| `costlier` | proved, but the candidate used more commands in 60 sampled runs (`--no-cost` or `"cost": false` skips this) |
| `unconfirmed` | the solver found a counterexample that no concrete run reproduces; not accepted |
| `effects_mismatch`, `unsupported`, `timeout`, `error` | not accepted |

## What is proved

`mcverify gen` writes a Lean file whose final theorem is

```lean
theorem verified : Verified refFiles candFiles "FN"
```

where `refFiles`/`candFiles` are the literal texts of every file each side
reaches. `Verified` (Mcf/Equiv.lean) says: parsing+resolving those texts
yields ASTs `ref`, `cand`, a shared slot/storage table and the bodies of
every recursive function either side reaches, such that

1. `EquivSpec`: for EVERY oracle `O` answering the recursive calls (the
   same one on both sides) and every initial state satisfying the
   precondition,
   * every **observable** slot ends with the same value,
   * every touched **storage list** ends with the same length and every
     in-range element agrees (same kind; an int's value; a compound's
     mentioned fields and the identity of its unmentioned ones), and
   * the **effect log** (`say`, `tellraw` with the scores it reads,
     `setblock`, `fill`, `summon`, `kill`, `schedule`, and the effects of
     recursive calls) is identical: same texts, same order, equivalent
     path conditions;
2. `BodyRel` for each recursive function `g` (Mcf/Dead.lean): `g` has two
   sets of DEAD slots, `I` (its result does not depend on their entry
   values) and `U` (they may end different). From any two states that agree
   outside `I`, the reference and candidate bodies end in states that agree
   outside `U`: every other slot, every list, every effect. A recursive call
   inside a body promises no more than that: its `U` slots come back with
   arbitrary values, chosen separately for the two sides (`Junk`). With
   both sets empty this is plain equality of final states.

3. with hints, for each closed form: `SumRel` (one iteration of the
   reference, its recursive call replaced by the closed form, equals the
   closed form) and `TermRel` (it calls only itself, and `decreases` holds);
4. `SelfRel`: the reference body on its own respects the dead sets.

`EquivSpec` reads the recursive calls the same way, so a program that looks
at a slot its callee left dead is not provable. The dead sets (a guess of
`Scan.guessDead`) and the hints are NOT trusted: `Verified` holds for
whatever makes the proofs go through, and `Verified.sound` does not mention
them.

`Verified.sound` turns this into a statement about the real programs, also
those that never end (a game's main loop). `runTo d` runs a program with its
recursive functions running their own bodies, cut at recursion depth `d`. The
log of a run holds its effects and, at each recursive call, a snapshot of
every score and list the call starts from (scratch registers masked). Then,
for every initial state satisfying the precondition:

* **everything the candidate does, the reference does**: for every `d'` and
  every large enough `d`, the candidate's log at `d'` is the beginning of the
  reference's at `d`, except that it may lack some of the snapshots (an
  unrolled or replaced loop makes fewer calls);
* **everything the reference does, the candidate does**: for every `d` and
  every large enough `d'`, the reference's effects at `d` are the beginning
  of the candidate's at `d'`;
* **one ends exactly when the other does**, and then all observable slots,
  lists and effects are equal.

So for an endless loop the statement covers its scores and storage at every
call the candidate makes, not only its output. A candidate that stops, or
that spins without doing what the original does, is not provable
(`endless_*` cases). It says nothing about how LONG a run takes: where the
command limit or the scheduler cuts a run is not part of the model.

Observable = every slot either side mentions except the scratch set
`$r<N>`, `$arr_result`, `$arr_set_val`, `$fmul_t`, `$code`, `$apply_arg_*`,
the hidden macro-argument slots `$macro:*`, and the macro-argument record
`mcaml:tmp args` (dead at function exit by MCaml's runtime conventions).
Two exceptions make scratch observable: registers, in a function that shares
its caller's frame (`_call<N>`, `__arm<N>`, or any that reads a register it
did not set), and `$arr_result`, when the reference itself writes it (the
getters). That scratch is dead at exit is trusted, for recursive functions
as for others; `dead_regs.py` tests it on whole builds (see "Results").
`param_N` is observable (conservative). The function's **return
value** is observable too, as the slot `@return/frame.val`: 0 when it
returns nothing, fails or returns 0, which vanilla's `if function` and
`store result` cannot tell apart. Preconditions: `$c256 = 256`; every slot
is SET on entry; every storage list the program touches exists and has
non-negative length.

### Side conditions (Mcf/Scan.lean)

The preconditions are assumptions about callers, so `Verified` also requires
`Scan.violations = []`, a static check that the candidate leans on them no
more than the reference does:

* **registers**: it writes no `$r<N>` the reference does not write (call
  windows: callers do not save registers they know the callee leaves alone);
* **unset scores**: it tests, `get`s or displays no score that may be unset
  unless the reference does so under the same conditions (`param_N` counts
  as set where the reference reads it). A score named in a `cmd!` that may be
  unset must behave like some number in EVERY function that runs, also in
  those the rewrite leaves alone: `given` lines, closed forms, unrolling and
  dead slots all use what an unchanged function's conditions imply
  (`unset_given_*`, `unset_sum_bad`, `unset_unroll_bad`);
* **lists**: it reads or writes no list the reference never touches, and
  drops no test that a list exists.

**Creating a score or a list is an effect.** `scoreboard players add X vars 0`
changes no value, but an unset `X` now exists and later conditions on it can
pass; `append` then `remove` leaves an empty list where there was none. So
`Parse.addGhosts` gives each such score and list a hidden slot
(`@set/isset.X`, `@set/islist.L`) that is set wherever it is created and must
match at the end and at every call; `if data storage <list>` reads it
(`created_*` and `list_*` cases). Names the compiler uses for itself
(`$r<N>`, `$ref_*`, `param_*`, `$ret`, the `mcaml:stk` and `mcaml:tmp` lists)
have none: compiled code sets them before it reads them. That is a
convention, not a check: a hand-written `cmd!` that CREATES a score with such
a name (`add $ref_x_1 vars 0`) can get a wrong `proved`. Reading `$ref_*` in
a `cmd!` is fine.

The scan is trusted: it is a definition, not a theorem. `fuzz.py scan`
checks its claims against sim.py with scores really unset.

Limits of the recursive rule: the oracle is uninterpreted, so two calls
agree only when their entry states are provably equal outside `I`. An
existing file is proved for every entry state: a loop body that replaces
`$ref_licm_0` by the constant its wrapper stored there is refuted
(`dead_loop_const_bad`), because others may call that file. A new private
copy may rely on such a fact, with a `given` line, since every call to it is
in the proof (`entry_fact_ok`). Typing `/function mcaml:<private file>` by
hand is not covered. A paused loop resumes with its `param_N` restored and
all other scores as it left them; that nothing changes those in between is
the scheduler's rule (one program at a time), not proved here.

`mcequiv.py` tries up to four modes and reports the one that worked:
`modular`, `modular+dead`, `inline`, `inline+dead`. The `dead` modes
(`MCF_DEAD=1`) use the guessed sets and inline the `_call<N>` save/restore
helpers of recursive functions; the others use empty sets.

### How the proof is found (Mcf/SymExec.lean)

`mc_symexec` executes both programs one command at a time (always the
innermost pending `runList`, so inlined callee bodies run first) and
`generalize`s every new state component into a fresh variable with its
defining equation (SSA form). Storage lists are functions
`has/val : Val → Nat → …`; a written list becomes a function variable with
a pointwise equation, unfolded on demand by `mc_finish`.

Components are HASH-CONSED: a component structurally equal to one already
named is rewritten to that name. Components are named innermost first and
the initial state is named before the first step, so the defining equations
are in exactly the form later steps produce. The two programs then share
every common subcomputation, and wherever they agree their final states are
syntactically equal (self-checks close by `rfl`; a 32-bit multiplication
compared bit by bit would be a hard SAT problem instead).

`mc_finish` unfolds list reads, adds Ackermann facts for reads of the
uninterpreted initial storage, splits the goal into conjuncts and gives
each its own cone of influence; `bv_decide` decides each one or produces a
counterexample.

Performance lessons (each one cost a timeout): goals are DAGs, so every
traversal must be cached (`Expr.forEach'`, never `Expr.find?`); programs are
printed as chains of constants so `simp` never walks the rest of the
program; record updates around a call (`St.haltedTo`, `St.orHalted`) are
only unfolded once the callee has finished, or the unfinished callee gets
copied into every field; `Sem` matches are exhaustive and non-overlapping
(overlapping arms gave conditional equation lemmas that made KERNEL checking
explode); a negative literal list index is a separate `Idx.fromEnd` (a
negative literal under a `bif` did the same); the `Bool` simp lemmas
(`Bool.cond_true`, `Bool.and_true`, …) are replaced by proof-carrying copies
(`cond_true_p`, …): core's are `rfl` theorems, which `simp` applies with no
proof term, and the kernel re-checked `bif true then R else x ≡ R` (R itself
a `bif` on `BitVec.sle a b`) by unfolding `sle` down to
`Nat.ble … 4294967296` and recursing on the literal (`(kernel) deep
recursion detected`, and slow kernel checks generally); effect lists stay
`xs ++ [e]` chains while stepping and are named like every other component
(normalizing them to a literal list at each effect made every step linear
in the effects so far: the graph-demo functions inline thousands of
`setblock`s), `mc_finish` puts them back and compares entry by entry.

Lessons from modular mode (`suite/run_all`: 105 opaque calls, 63 min →
6 min):
* an oracle result `O g (St.mk …)` is named as ONE variable before its
  components (`isOracleApp` in `stateComponents`), else each of the
  caller's ~126 components carries the callee's whole entry state;
  `oracleCongrDefs` then merges two named results whose entry states are
  provably equal (`vb := va`);
* naming and hash-consing are SYNTACTIC (`synGeneralize`, `rewriteHits`):
  `MVarId.generalize`/`rewrite` match each term against every same-headed
  subterm with `isDefEq` (seconds per step with 100+ `getAt … ` components);
* the goal rebuilt by `synGeneralize` is assigned as `id ?new es refls`,
  not `?new es refls`: once `?new` is a lambda, `instantiateMVars`
  beta-reduces the latter, substituting into the whole remaining proof at
  every step (quadratic; this alone was 7 minutes on `run_all`);
* `pruneHyps` is a worklist over variables with one hypothesis cache per
  `mc_finish`, and when most hypotheses go it rebuilds the goal over what
  is kept rather than clearing (each `clear` copies the context);
  syntactically trivial conjuncts close before pruning.

Debugging: `MCF_DEBUG_LOG=FILE` appends one line per executed command with
its timings (Lean holds a command's own output until it ends, so a hung
proof shows nothing otherwise).

### Trusted base

* the Lean kernel;
* `Mcf/Sem.lean`: the semantics, checked against the decompiled server
  (see "Validation against the decompiled server");
* `Mcf/Parse.lean` + `native_decide`: the generated file checks
  `resolvePair refFiles candFiles FN = .ok (ref, cand, tab, bodies)` with
  `native_decide`, which trusts Lean's compiler (`#print axioms verified`
  lists the `native_decide` axioms). Replacing it with kernel `decide` is a
  possible hardening step;
* `Mcf/Scan.lean`: that the side conditions above are the right ones;
* `mcequiv.py`, for reading Lean's output: `proved` needs exit code 0, no
  error, and `#print axioms verified` listing only `propext`,
  `Classical.choice`, `Quot.sound` and the native-computation axioms.

`norm` in `oracleN` rebuilds each callee's entry state with the slot and
list counts of the table; `Mcf/Norm.lean` proves that this is the identity
on every state a run reaches.

Not trusted: `Mcf/Print.lean`, `mcverify`'s generator,
`mc_symexec`/`mc_finish` (all of their output is re-checked). Which calls
become oracle calls (`Parse.onCycle`, a textual call-graph scan, and
modular mode's `sameFile`) is not trusted either: any choice is sound,
since `Verified` quantifies over the choice.

## Supported subset

Scoreboard: `scoreboard players set/add/remove/get/operation` (all
operators incl. `><`), `execute` with `if|unless score … matches <range>`,
`if|unless score A <cmp> B`, `if|unless data storage <path>`,
`store result|success score|storage … int 1`, `run`; `return <n>`,
`return run <cmd>`.

Calls: `function mcaml:<f>` and `function mcaml:<f> with storage <rec>`
(macro functions: `$` lines whose `$(m)` is a list index). Calls to
non-recursive functions are inlined; calls to functions on a call-graph
cycle (either side) are oracle calls, their bodies checked separately.

**Modular mode (default).** A call to a function `g` whose file text is
identical on both sides (and every file `g` reaches is identical too) is
also made an oracle call, instead of being inlined: `g`'s body joins the
checked bodies and, being the same text on both sides, its `BodyRel`
holds for the text itself (`bodyRel_self`). This keeps the inlined size proportional to the code
that changed, which is what an LLM rewrite of one function produces.
Two oracle applications `O g S1`, `O g S2` are merged when `S1 = S2` is
provable (`oracleCongr` in Mcf/SymExec.lean, Ackermann congruence; each
side proof is `bv_decide`). The catch: the oracle needs the two states
to be equal at the call, scratch registers included, so a candidate that
permutes registers before an unchanged callee fails modularly;
`mcequiv.py` then retries with every non-recursive call inlined
(`MCF_INLINE=1`). `MCF_NO_RFL=1` (set by `selfcheck.py`) proves even
identical bodies with the symbolic engine, so the self-check still
exercises it.

Storage: lists (`mcaml:heap`, `mcaml:objpool cells`, `mcaml:stk frames`,
…) with `data get`, `data modify … set value [...]`/`append value <lit>`,
`data remove …[i]`, element and field paths with literal, negative, slot or
macro indices; scalar record fields (`mcaml:tmp args.idx`) as slots.

Refused on purpose, because vanilla rejects the file or means something else
(each has a case under `cases/parse_*` or a note there): non-canonical
integers, double spaces, line continuations, uppercase function names,
spaces inside a literal, the holder `*`, macro arguments anywhere but a list
index, tellraw text that is not strict JSON, the result of a command whose
result is not modelled (`say`, `data modify`, …), and a scheduled function
whose files differ between the two sides.

World: `setblock`, `fill`, `summon`, `kill`, `say`, `tellraw` (score
components are read), `schedule function` — opaque effects in the log.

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
| `execute if/unless score` on an UNSET score is false (so `unless` passes); `operation`/`add` create unset scores as 0; `scoreboard players get` on unset throws | `ExecuteCommand.checkScore`, `ScoreboardCommand.getScore`, `Scoreboard.getOrCreatePlayerScore` | the unset-score side condition, and a hidden slot per score that may be created (`Parse.addGhosts`) |
| `execute store … storage <path> int 1` swallows a failing store (missing parent, index out of range, field on a non-compound): the command still succeeds | `ExecuteCommand.storeData` (catches `CommandSyntaxException`) | `swrite` gate |
| `data get storage <path> 1` on a missing path or a non-numeric tag throws: `store result` sees 0, `store success` 0 | `DataCommands.getData`, `NbtPathArgument.NbtPath.get` | `sread` |
| List index `[i]`: negative counts from the end (`size + i`); out of range = no match | `NbtPathArgument.IndexedElementNode` | `nidx`, `Idx.fromEnd`, `inRange` |
| `storage <id>` resolves to the live compound (writes are visible to later reads in the same tick); lists may hold mixed element kinds | `CommandStorage.get`, `ListTag` | one `LSt` per list, field 0 = "is an int" |
| A macro function substitutes its arguments when CALLED (later writes to the record do not reach the running body); a plain function ignores `with` | `MacroFunction.instantiate`, `PlainTextFunction` | `bindArgs` into hidden `$macro:<f>.<m>` slots |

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
7. (2026-12-08) A storage index below `-len` (e.g. `cells[-2]` on a
   one-element list) wrapped around to a Python negative index and read or
   wrote a real element; vanilla fails the command. sim.py now raises, as it
   already did past the end (`data get`/`set`/`remove` and nested paths).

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

## Fuzzing (`fuzz.py`)

```
python3 verify/fuzz.py model   --seed S --count N   # Lean model vs sim.py, random programs
python3 verify/fuzz.py server  --seed S --count N   # both vs a real vanilla server
python3 verify/fuzz.py scan    [--builds ROOT]      # static scan vs runs with unset scores
python3 verify/fuzz.py mutants [--builds ROOT]      # try to get a wrong `proved`
```

`mutants` changes a random or compiled program, asks for a verdict, and
attacks every `proved` with sim.py; a difference is a soundness bug.

Known limits: a `cmd!` that creates a score under a compiler name is not
seen (above); the cost check is a sample; `store … run function` is
unsupported; a rewrite whose register use differs across a recursive call
usually ends `unconfirmed`.

## Results so far

After score and list creation became visible (2026-12-30, 6-core VM):

* `mcequiv.py cases`: 137/137 as expected; `test_mcequiv.py` passes.
* `fuzz.py mutants`, which now also compares which scores exist: 300 random
  programs (144 proved) and 200 rewrites with hints (10 proved), 0 wrong.
  `scan` 1000 and `model` 500 programs: 0 bad.
* Two rounds of hand-written attacks by a second reviewer: all stopped but
  one, the compiler-name limit above. The second round found 5 wrong proofs
  (hints that used an unchanged function's test of an unset score), since
  fixed.

Earlier versions, including the one described next, did give wrong `proved`
verdicts for programs whose `cmd!` creates scores or lists. The self-check
was repeated for every build but `graph`: 429 of 429 supported functions
proved (214 unsupported). `test_accept.py` 11/11.

Checker with the two-way theorem, entry conditions, unrolling and closed
forms (2026-12-30, on a 6-core VM; compiled programs from the compiler as of
`d93ff01`):

* `mcequiv.py cases`: 113/113 as expected at the time.
* `scripts/demos/superopt/`: 4 rewrites proved and accepted, 5.8 to 200,000
  times fewer commands (its README has the table).
* `fuzz.py mutants`, each `proved` one attacked in sim.py, **0 wrong**, 0
  errors: 300 of rewrites with hints (`--hints`: 16 proved), 300 random
  programs (151 proved), 150 of recursive compiler output (`--recursive`: 4
  proved, 15 timeouts, so a weak test).
* `fuzz.py model` (1000 programs): 0 mismatches. `fuzz.py scan` (1500
  programs, 599 compiled functions): 0 bad.
* `dead_regs.py`: 1139 runs, 0 bad.
* `diff_sim.py` over the 11 canary builds: 0 mismatches, 1 function timed
  out.
* `test_accept.py` 7/7, `test_mcequiv.py` 6/6.
* `selfcheck.py --mem 4500 --jobs 5 --wall 1800`: 595 of the 599 supported
  functions **proved** equal to themselves, none refuted. The other 4
  (`dijkstra_step`, `prim_step`, `bfs_step`, `ek_step`, all in `graph`) were
  killed for lack of memory on the 6 GB VM, so they are not checked. `graph`
  took 6.4 hours, the ten other builds 8 minutes.

Known gap: 214 of the 813 functions of those builds are `unsupported`. Since
heap cells are read through one copy (`data modify storage mcaml:tmp cell set
from …`) and closures dispatch by a macro function name, functions that use
lists, records or closures mostly need forms `Parse.lean` does not have yet.

A step of the prover costs about 40% more than before the two-way theorem;
only the largest functions notice.

Previous checker (2026-12-28): 73/73 cases; all 817 functions of the canary
builds supported and **817 proved** equal to themselves; `fuzz.py mutants`
2989 `proved` of 7600, 0 wrong; `fuzz.py server` 4400 random programs on a
real 26.3 server, 0 mismatches.

The fuzzers did find wrong `proved` verdicts in earlier versions of the
checker (user scores tested while unset, a command hidden behind a lone
carriage return, selectors that read scores, and others). Each has a case.

Older results (before the side conditions and fuzzers):

* `mcequiv.py cases`: 25/25 as expected (incl. `call_modular_ok`/`_bad`:
  a rewrite before an unchanged, opaque callee). Proved: relu as `max(0,x)` (2
  commands vs 5), `classify3` as `matches` ranges (4 vs 11), `x%2 =
  x-(x/2)*2` under floor semantics, `$c256` precondition, hand-inlined call,
  early `return run`, a gated store as one chain vs nested `run execute`, a
  storage store/load round trip, a macro index, and recursive `fib` with the
  sum's operands swapped. Refuted with concrete witnesses: `classify3`
  off-by-one at 10, `x % -2` at -1, wrong relu at -1, swapped `say` order, a
  candidate assuming `a/0 = 0`, a store whose gate was dropped, a wrong
  store/load index, a wrong macro index, `fib` with base case 1.
* Self-check sweep (`selfcheck.py`, every function of the 11 canary builds
  against itself, modular mode, 2 jobs, 1200 s wall each, 2026-12-09): all
  834 functions in the supported subset, **834 proved** (median 1.8 s; max
  494 s, `suite/run_all`; total 2.3 h of proof time). The previous sweep
  (inlining every non-recursive callee, 3 jobs) left 28 timeouts, all
  700-7000 commands per side after inlining; modular mode keeps unchanged
  callees opaque (`prim_step__for25__body`: timeout → 14 s). Use at most 2
  jobs on an 8 GB machine: with 3, Lean processes swap and time out.
* `diff_sim.py` over all 11 builds (834 functions x 40 trials, sim chain
  limit 10^6): **0 mismatches**. 3 functions (deep-recursion stress tests)
  timed out on every trial on the Lean side. Many trials are skipped because
  sim.py raises on an out-of-range storage index (random pool indices rarely
  hit an element), so storage coverage per trial is thinner than scalar.
  The sweep found sim.py bug 7 above.
* Stage-3 case: `a % b = a - (a/b)*b` holds for ALL `b` under the real
  semantics (at `b = 0` both sides leave `a`; the earlier "counterexample
  b = 0" came from the old, wrong div-by-zero model), but symbolic
  multiply/divide exceeds `bv_decide`'s budget even at 300 s: it needs a
  lemma, not brute force.
