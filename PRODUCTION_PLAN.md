# MCaml production-readiness plan

Written 2026-12-07 from the "what keeps MCaml from being a production-grade
compiler" review and the work that followed it. Items are grouped by the
review's six gap areas; the **Recommended order** at the bottom says what
to do first. `TODO.md` stays the home for individual cross-cutting bugs;
this file tracks the larger program of work.

## Ground rules (apply to every item)

- **Output-preserving changes** must pass `python3 tools/verify_identical.py`
  (224 corpus compiles vs a baseline revision, byte-identical) plus
  `python3 tools/verify_canary.py` and `dune test`.
- **Output-changing changes** (optimizer, codegen, semantics) need sim
  checkers green in `verify_canary.py`, a deliberate canary re-baseline
  recorded in the commit message, and an `MCAML_NO_<X>=1` toggle that
  restores the old output byte-for-byte (verify with
  `verify_identical.py --env MCAML_NO_<X>=1`).
- Locations and debug info must never change a decision: keep
  `MCAML_NO_LOCS=1` and `MCAML_DEBUG_INFO=1` (comments stripped)
  byte-identical to the default build. Any new size/shape/position
  heuristic in a CFG pass must ignore `IMark`.
- One commit per item; check that each new test fails on the old code
  before relying on it.

## Done (2026-12-07)

| Commit | What |
|---|---|
| `428a999` | `Ast.Loc` + `srcloc.ml`; `file:line:col` on lexer/parser/type/pipeline errors (include-aware); positional input file; `unbound function` error; types in unify messages; `MCAML_NO_LOCS` canary check |
| `50f93d3` | Bare string literals rejected; `tools/verify_identical.py` |
| `190cb62` | `MCAML_DEBUG_INFO=1`: `# file:line` markers via `KMark`/`IMark`; debug-minus-comments == default enforced |

---

## 1. Diagnostics (remaining)

- **1a. Positions of variables — DONE.** Names carry no `Loc`; their
  position is found by the identity of the token's string
  (`Srcloc.loc_of_name`), so no shape match changed. An unknown variable,
  a wrong argument, condition, operand or returned value is reported at
  itself. Literals still take the enclosing expression's position.
- **1b. Errors after typing — DONE.** Lowering errors point at the
  offending name or let right-hand side; errors only the CFG passes can
  raise (regions, `Array.make` length) and errors about declarations
  (types, vals, function names) used to have no position and now do.
- **1c. Internal-sounding messages.** ~140 `failwith` sites in
  alpha/knormal/codegen/closure_layout read like compiler internals
  ("match lowering: no refutable column"). Sweep the user-reachable ones
  into plain-language messages; mark truly-internal ones `internal error:`.
  _Done (branch `lane/1c-messages`): every user-reachable `failwith` is
  pinned by a broken program in `tools/verify_canary.py` BROKEN; the
  canary also fails if any of them reports `internal error`._
- **1d. One error per run.** No error recovery: typing stops at the first
  error. Collecting per-function errors (type each def independently,
  report all) is cheap and helps the LSP (6d).
  _Done (branch `lane/1d-multi-errors`): alpha, typing and knormal/CFG
  lowering each run on every def and report, per user function, its
  earliest error by position among the def and the helpers lifted out
  of it, sorted by location (exit 2, no files). A def that fails to type
  is rolled back (undo trail) and gets a scheme keeping only its fully
  written annotations (or none, when the body types without them), and
  for_lift's typing oracle no longer keeps bindings, so callers report
  no follow-on errors. Whole-program phases (parse, for_lift,
  build_sigs, codegen) still stop at the first error._
- **1e. Warnings — DONE** (`src/warn.ml`, `-w SPEC` / `MCAML_WARN`): unused
  names, definitions no entry reaches, and a `cmd!` that needs `@s`/`~`
  but may run after a pause; unused parameters and shadowing are opt-in.
  The language server shows the first kind. Possible additions: a
  discarded non-unit result, a ref that is set but never read.

## 2. Silent miscompilation / soundness holes

- **2a. `TInt` fallback for locals.** A call through a local whose type is
  not (yet) a known `TFun` — e.g. an unannotated HOF parameter — still
  falls back to `TInt` in typing (`typing_infer.ml` App arm). Make HM
  infer the arrow (unify the callee's tvar with `TFun(fresh…, fresh)`)
  and drop the fallback; knormal's closure_env must then learn TFun from
  the zonked param type.
  _Done (branch `lane/2a-hof-inference`): no knormal change was needed
  (normalize_fun already seeds closure_env from TFun params). Finding:
  the fallback silently accepted ill-typed programs, e.g. a bool result
  of an unannotated HOF param used as an int; now a type error.
  `scripts/tests/test_hof_inference.mcaml` is a canary suite._
- **2b. `$ret` cross-tick hazard.** CLOSED by 3d (it remains only with
  `MCAML_YIELD_UNWIND=0`). Was: documented (README tick-hazard
  section, compile-time rejection tried and reverted — `main.ml:323-387`).
  Revisit only with a design that tracks "value produced by a guarded
  loop" through the CFG.
- **2c. In-game confirmations — DONE 2026-12-08** (headless vanilla 26.3
  server, `verify/diff_server.py chain-cases` / `chain`; results in
  `tools/MANUAL_TEST.md` step 8). The sim's one-per-line chain model was
  wrong: vanilla charges 1 per function invocation, 1 per execute
  subcommand (even after a failed condition) and 1 per reached terminal
  (`return <n>` free); sim.py now models that and matches the server
  exactly (test_all `driver(10)` 6786, graph `bfs_step` 67653 — the
  bfs freeze at 65536 explained; old model: 6001). `#` lines cost
  nothing (debug-info builds count the same). int32 wrap of `+= -= *=`,
  `MIN_INT / -1 = MIN_INT`, `MIN_INT % -1 = 0` confirmed; sim.py and
  const_fold agree (`verify/tests/int32_wrap.mcaml`). Entity
  selector forks are now modelled (fix/sim-divergences: per-source
  fan-out, stores and chain costs measured on the server, together with
  out-of-range NBT paths, function results and failed calls;
  `tools/test_sim_semantics.py`). A game-client spot check of the model
  is optional.

## 3. Runtime model

- **3a. Mutual tail calls** — DONE (lane/3a-mutual-tail): tail calls to
  other functions lower to `return run function mcaml:<callee>`
  (`src/mutual_tail.ml`, `MCAML_NO_MUTUAL_TAIL=1` to disable). Was:
  save/restore frame helpers on the NBT stack; deep mutual recursion hit
  the chain limit. Tail calls through
  a closure are frameless too since 2026-12-28. Follow-up: arm outlining keeps runs containing the dispatch inline.
- **3b. Non-tail call cost** — DONE for non-recursive calls
  (lane/3b-call-cost): call-graph slot windows (`src/call_windows.ml`,
  `MCAML_NO_CALL_WINDOWS=1` to disable) make a caller's slots disjoint
  from everything its callees write, so only calls inside a recursive
  SCC still save/restore through NBT. Recursive calls
  (2026-12-28): branch conditions are reset instead of saved and the
  per-call list initialisation is gone (fib -9%, tree walks -6%
  commands). Open: two calls in a row still push and pop a frame each.
- **3c. No GC.** Regions only (DYNMEM_PLAN §3.3 decided against `free`).
  Long-running programs allocating outside a region grow without bound.
  Upgrade path per the plan: tracing GC over the same objpool IR.

- **3d. Pausing at any call depth — DONE** (default; `MCAML_YIELD_UNWIND=0`
  restores tick_guard)**.**
  tick_guard's yield returns one level, so a loop called from anything
  but the top breaks its caller (README hazard, 2b), and per-loop
  budgets let nested loops overrun a tick. The scheduler unwinds the
  whole stack through function return values (`execute if function`),
  resumes from continuation chains via a `__resume` dispatcher, and
  keeps one global `$budget` per tick. Merged in PR #37:
  0. rebased onto main (4a DFE, 3a mutual tail, 3b call windows, P1/P2);
  1. one task at a time: busy guard on every entry point, `$busy` as the
     done flag, a pause saves the `param_N` it needs (a player writes
     them before a refused call);
  2. tick_split cuts are conditional checkpoints (a cut used to return
     one level: a caller got half a result);
  3. checkpoints in recursion without a loop (non-tail, tree, mutual
     tail): O0 stress went from 988,641 commands in one tick to 30 ticks
     of at most 53,144 at a 60,000 budget;
  4. pricing in vanilla's measured chain cost, callees included, and the
     dispatcher charges each resumed record (unwinding a deep stack used
     to run uncharged); a progress token keeps any budget live;
  5. constant-trip loops inside self-charging units need no checkpoint;
  6. tight loops are chained through K = 4 copies (one checkpoint per K
     iterations): mc_test_suite commands -12%, generated lines +28%.
  7. (follow-up, replaces PR #34) tick_split cuts by vanilla's chain cost
     with callees counted, and a unit above budget/20 can no longer run
     uncharged after a refill or resume. Before, a guard-heavy function, a
     function making many calls and a loop with a heavy body were each cut
     off at 65536 with no or a wrong result (`tools/sim_check_ticks.py`).
  Decided (2026-12-15): no concurrency — one task at a time is the model.
  Open: a resume runs as the server (`@s`/`~` lost across a pause).

## 4. Scale and modularity

- **4a. Entry points + dead-function elimination.** DONE (`src/dfe.ml`; `-e f`, `MCAML_ENTRIES=f,g`, `pub fun`). Add an explicit entry
  set (`pub fun` marker or `MCAML_ENTRIES=f,g`); remove unreachable
  functions; then dead-val elimination runs on the survivors. Closes the
  MineTorch LUT bloat (`lib/math.mcaml` ~1024 LUT entries in
  `__globals_init`; TODO.md "Still open").
- **4b. Configurable namespace and objective.** `mcaml:` and `vars` are
  hard-coded (`codegen_helpers.ml` `obj_name`, every `function mcaml:`
  string, packer, sim). Two MCaml packs in one world collide. Thread a
  `--namespace`/`--objective` option through codegen, packer and sim.
- **4c. Module system / separate compilation.** `include` is textual.
  Needs namespaced top-level names at minimum.
- **4d. Standard library.** Only `lib/math.mcaml`. Lists/options/arrays
  helpers would follow 4a (otherwise every helper bloats every pack).
- **4e. Deferred language items** (from the 2026-07-11 limitations
  report): strings as a feature, closures in data fields (DONE), G4c,
  region-in-non-entry.

## 5. Verification

- **5a. Differential fuzzing.** DONE (`tools/fuzz/`, see CLAUDE.md). Generate random well-typed programs
  (ints, bools, ifs, lets, tail and non-tail calls, arrays, refs, ADTs,
  lambdas), compile with default vs `MCAML_O0=1` (and each `MCAML_NO_*`
  toggle), run both in `sim.py`, compare `$ret` and `say` output. Every
  past bug hunt found real optimizer bugs; this automates the hunt.
  Shrink failing programs before reporting.
- **5b. In-game automated testing.** Run suites against a real server
  over RCON (load pack, `/function`, read scores) to check `sim.py`
  itself — the floor-division episode showed sim and const_fold can
  agree and both be wrong.
- **5c. Unit coverage.** DONE for the priority targets (regalloc,
  copy_prop/local_cse/dce, unroll, sroa, strength_reduce, closure_spec):
  invariant tests on hand-built CFGs in `test/test_{regalloc,m3a,unroll,
  sroa,strength_reduce,closure_spec}.ml`, each mutation-checked. Most
  other modules are still covered only by end-to-end canary hashes.
- **5d. MineTorch re-audit** (TODO.md): `int8_ref.py` still models trunc
  division; switch call sites modelling MCaml ops to floor and re-run.
- **5e. MineTorch harness args.** A non-flag CLI argument is now read as
  the input file (`./mcaml prog.mcaml`). Check MineTorch never passes
  stray positional args to `./mcaml`.

## 6. Tooling (in flight)

- **6a. Variable map sidecar.** DONE (`debuginfo.ml`; semantics: a variable is listed at line L iff its vreg is live at a marker for L). With `MCAML_DEBUG_INFO=1`, write
  `<out>/debuginfo.json`: per function, per physical slot `$rN`, the
  source variable(s) it holds and over which marker/line ranges
  (regalloc reuses slots, so it must be range-based). Source names come
  from alpha (`x_3` → `x`); thread the vreg→slot assignment out of
  `regalloc_cfg.ml` with the IMark positions. Must not change output
  (debug-info invariant).
- **6b. Step debugger in `sim.py`.** DONE (`sim/debug.py`, `tools/test_debugger.py`). `python3 sim/debug.py <outdir> <fn>`:
  break at `file:line` (markers), step / next / finish across
  `function mcaml:` calls, backtrace from the call chain + `mcaml:stk
  frames`, print variables by source name via 6a, print raw scores.
  Location-only breakpoints work without 6a.
- **6c. VS Code debug adapter (DAP)** over 6b. **DONE**: `sim/dap.py`
  (debug type `mcaml` in `tools/vscode-mcaml`), tested by `tools/test_dap.py`.
- **6d. Language server.** Separate executable (new dune target; e.g.
  `linol`) running lex→parse→alpha→typing per edit: diagnostics (from
  the located errors; better with 1d), hover types (typing tables),
  go-to-definition (alpha binder → Loc). Plug into `tools/vscode-mcaml`.
  *Done (lane/6d-lsp):* `lsp/mcaml_lsp.exe` (yojson, hand-rolled
  JSON-RPC); diagnostics cover the front end through knormal/cfg_build;
  `tools/test_lsp.py` in verify_canary. Open: hover for `let`s inside
  `for` bodies (for-helpers are not typed), multi-error diagnostics
  once 1d lands, errors from the whole-program passes (inline /
  closure_spec / monomorphize / closure_layout — internal-error
  invariants plus `MCAML_STRICT_HOT`) are not reported.
- **6e. REPL.** DONE (`tools/repl.py`, tested by `tools/test_repl.py`;
  `--server` runs on a real vanilla server over RCON,
  `tools/repl_server.py`). Accumulate defs, wrap each expression in a temp entry
  function, recompile, run in sim, print `$ret`; or the same loop over
  RCON (shares 5b's plumbing).
- **6f. Formatter.** Lexer must preserve comments first; then an AST
  pretty-printer (strip_locs-aware). **DONE** — `mcamlfmt` (src/mcfmt.ml,
  fmt/), gated by tools/verify_fmt.py; the repo's sources are not yet
  reformatted.
- **6g. Language spec.** DONE (`docs/SPEC.md`; new pins in `scripts/tests/spec_pins.mcaml` + `tools/sim_check_spec.py`). One document consolidating semantics now spread
  over CLAUDE.md caveats and code comments; each rule cites the test
  that pins it.

## 7. Optimizer (pre-existing approved plan)

`~/.claude/plans/mcaml-survey-the-staged-squid.md`: P1 LICM for scalars
via `$ref_licm_<n>` carriers, P2 post-optimize re-inline round, P3 SR
step≠+1. Output-changing — follow the ground rules.

- **P1 — DONE** (PR #17): `licm_scalar.ml`,
  `MCAML_NO_LICM_SCALAR`; pinned by `scripts/tests/test_opt_plan.mcaml`.
- **P2 — DONE** (PR #22):
  `Inline.run_post` + `ref_fold.ml`, `MCAML_NO_INLINE2` / `MCAML_NO_REF_FOLD`.
- **P3 — open** (PR #25): fires only in its own tests so far.

---

## Recommended order

1. **6a + 6b** — finish the debugger thread while the debug-info design
   is fresh (6b location-only first if 6a's regalloc plumbing grows).
2. **5a** — differential fuzzer; highest bug-finding value per effort.
3. **4a** — entry points + dead-function elimination (closes the LUT bloat).
4. **1a, 1c, 1d** — diagnostics polish; prerequisite quality for 6d.
5. **6d** — language server diagnostics.
6. **4b** — configurable namespace/objective.
7. **2a, 3a** — inference fallback removal, mutual tail calls.
8. Remaining: 5b/5c/5d/5e, 6c/6e/6f/6g, 3b/3c, 4c/4d/4e, section 7.
