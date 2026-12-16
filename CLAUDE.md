# MCaml

A small ML-like language that compiles to Minecraft `.mcfunction` files. Written in OCaml. Target use case: eventually implementing microGPT-style ML inference in-game.

Language semantics and the runtime contract are specified in `docs/SPEC.md`; every rule there cites the test that pins it (`scripts/tests/spec_pins.mcaml` + `tools/sim_check_spec.py` hold the pins written for it). Change a rule and its test together.

## Pipeline

```
source → lex → parse → alpha → partial_app → for_lift →
  Phase 1 (per Fun): type → knormal → tco → cfg_build → function table
  Phase 2a        : inline (leaf-splice over full table)
  Phase 2b        : monomorphize (specialize array-param templates)
  Phase 3 (per Fun): optimize (M3a → M4 loop_pass → M3a) → regalloc_cfg → codegen_cfg → files
  Phase 4         : tick_split (fan oversized files into __cont<N> chains via `schedule … 1t`)
  Phase 5         : tick_guard (prepend a 2-command per-iteration $tick_iters_<fname> budget guard at every TCO'd self-loop entry; yield path in <fname>__yield)
  (write)         : layout (MCAML_NESTED_FILES=1 only: move helpers into per-function folders, rewrite references)
```

The M4 loop_pass runs LICM → unroll → SROA between two M3a fixed-point
sweeps; the second sweep collapses the `ICopy` chains and dead element
slots that SROA leaves behind. Each pass has a `MCAML_NO_<NAME>=1`
A/B toggle.

M3c-1 introduced a two-phase driver so the inliner can see every caller
and callee at once. `codegen.ml` is split into `compile_def_to_cfg` (AST
→ cfg_func) and `compile_cfg_to_files` (cfg_func → files); `main.ml`
runs Phase 1 across every def, calls `Inline.run` on the whole function
table, then runs Phase 3. Disable the inliner with `MCAML_NO_INLINE=1`
for A/B measurement.

Historical note: before Milestone 2 the codegen emitted Minecraft commands directly from a tree walk over `kexpr`, and register allocation used a tree-shaped `future`-threading pass over the same IR. Both are gone. Every optimization pass from M3 onward runs on the CFG.

### Module layout

**Frontend**
- `source_include.ml` — pre-lex `include "path"` splicing (line-wise directive, once-per-file, includer-relative paths, `cat` semantics). Runs on the raw stdin text in `main.ml` before the lexer.
- `srcloc.ml` — source locations for diagnostics. `Source_include.expand_with_map` returns a per-line `(file, line)` map of the include-expanded text; `Srcloc.of_lexpos` resolves lexer positions through it. Error attribution is by **exception identity**: every pass enters an `Ast.Loc` node via `Srcloc.with_loc`, and the innermost `with_loc` an exception escapes records `(exn, loc)`; `main.ml`'s handlers print `file:line:col: ` via `Srcloc.loc_of_exn`. No raise site knows about locations, and a raised-then-recovered error (for_lift's typing oracle) can't lend its location to a later one.
- `ast.ml` — AST types. `Loc of Srcloc.t * expr` wraps every **compound** expression the parser builds, plus `cmd!` commands (BinOp/Cons/Index/Field/RefSet located at their operator token, the rest at their first token); value atoms (literals, `Var`, `Selector`, `Coord`, `Unit`, `Nil`) are never wrapped. Every pass passes `Loc` through; a shape match on a *compound* child must see through it (`Ast.strip_loc`, e.g. alpha's `a[i] := v` rewrite, knormal's `let x = ref/[|…|]/array_make` arms, `collect_globals`' val RHS). Locations are diagnostics-only: output must stay byte-identical with or without them. `Ast.strip_locs`/`strip_locs_def` remove them deeply (tests comparing AST shapes use it). `MCAML_NO_LOCS=1` strips them right after parsing; `verify_canary.py` builds every suite both ways and fails on any hash difference.
- **Debug info (`MCAML_DEBUG_INFO=1`)** — knormal's `Loc` arm emits `KSeq (KMark l, k)` at each new source line (deduped per function in lowering order); cfg_build lowers it to `IMark l` (no def/use, kept by DCE, cost 0) and restates the marker in force at each `KIf` at the head of its then/else/join blocks (codegen lays blocks out in DFS order, so a block with no leading marker — e.g. a value-atom base case — would otherwise inherit the previous block's line); `Debuginfo.tidy_markers` then drops, per final file, markers that mark no command (superseded by another marker, trailing, or restating the line in force); codegen emits an unguarded `# <file>:<line>` comment. Vanilla drops `#` lines at load; `sim.py` skips them; `tick_split` doesn't count them against the budget. **Invariant: a debug build with `#` lines removed is byte-identical to a default build** — markers must never influence a decision (the inliner's `size_of` filters them out; any new size/shape/position heuristic must too). Default builds contain no markers at all. Checked per suite by `verify_canary.py` and corpus-wide by `verify_identical.py --new-env MCAML_DEBUG_INFO=1 --strip-comments`. Debug builds also write `<out>/debuginfo.json` (`debuginfo.ml`): per function, per physical slot `$rN`, the source variables it holds and the marker lines at which each is live (`{"version":1,"functions":{f:{"slots":{"$r0":[{"name","vreg","file","lines":[[lo,hi],…]}]}}}}`). `Regalloc_cfg.alloc` calls `Debuginfo.record` read-only before rewriting operands; source names come from `Alpha.source_names` (filled only in debug builds) after stripping `$in<N>_`/`$un<k>_` prefixes, so temps/SROA/synthetic vregs are omitted. `verify_identical.py --strip-comments` ignores the sidecar. `typ` includes `TInt`/`TBool`/`TUnit`/`TSelector`/`TPos` plus `TArr of typ * int` and `TMat of typ * int * int` for arrays and matrices.
- `lexer.mll` — ocamllex source (generates `lexer.ml`, checked in).
- `parser.mly` — menhir grammar (generates `parser.ml`/`.mli`, checked in). Uses a `seq_expr`/`expr` split to avoid a reduce/reduce conflict between list-separator `;` inside `[| … |]` and statement-level `Seq`.
- `alpha.ml` — scope analysis; renames every user binder to `name_N` for uniqueness.
- `partial_app.ml` — explicit partial application: an under-applied call to a known top-level fun desugars to let-temps (supplied args evaluate once) + a lambda, which for_lift then closure-converts like any other. Skips targets with array/matrix/ref params; no implicit currying.
- `typing.ml` — type checker, split into units re-exported through this facade (`include` chain, so the historical `Typing.*` interface and `Typing.Error`'s identity are preserved): `typing_core.ml` (the shared `Error` exception + global tables: `fun_sigs`, `global_vals`, `adt_decls`/`ctor_info`, `record_decls`/`record_fields`), `typing_unify.ml` (HM unification engine, schemes/generalization, `subst_typarams`), `typing_decls.ml` (type/record registration + validators + `build_sigs`), `typing_patterns.ml` (pattern typing + Maranget usefulness), `typing_infer.ml` (the `infer` walk + `type_fun_def`). `App` types calls against the global `fun_sigs` table (populated from the post-for_lift program). Once `build_sigs` has run (`sigs_complete`), a callee that is neither a local, a constructor nor a registered function is an `unbound function` error (builtins at a wrong arity get an arity message); a callee that IS a local of not-yet-TFun type (unannotated HOF param) has its tvar unified with `TFun(fresh args, fresh ret)` (a local of any other type is a "not a function" error); only pre-build_sigs oracle calls still fall back to `TInt` (for_lift's oracle goes through `infer_speculative`, which undoes every binding it makes). A def is re-generalized after each lambda lifted out of it is typed (the helper solves the parent's captured tvars). Known limit: a HOF param captured by a `for` loop keeps its def monomorphic in it, because `__for` helper bodies are not typed on their own (pinned in verify_canary's BROKEN list). `unify_msg` appends `(got T1, expected T2)`; `unify_pair` names both sides for symmetric checks (binop operands, if branches, match arms, ref :=). Bare string literals are a type error (they used to type as unit and lower to nothing); Minecraft text goes through `cmd! "..."`, which is a `Command`, not a `Str`. Quirk: nested `Array` literals with matching inner lengths promote to `TMat`.

**Middle end**
- `knormal.ml` — A-normal form. `kexpr` has `KInt`/`KVar`/`KStr`/`KCommand`/`KBinOp`/`KLet`/`KIf`/`KSeq`/`KCall`/`KLoop` plus the M1 array primitives `KArrLitConst`/`KArrLitDyn`/`KArrGetStatic`/`KArrGet` and the indexed-store primitives `KArrSetStatic`/`KArrSet`. Arrays are not first-class runtime values: `let a = [| … |]` binds `a` to a compile-time storage ID via an internal `arr_env` table; arrays can't be passed to functions or returned in M1/M2. Indexed assignment: `a[i] := v` parses as `RefSet(Index1(a,i), v)` and `alpha.ml` rewrites that into dedicated `IndexSet1`/`IndexSet2` AST nodes so no parser change was needed.
- `tco.ml` — rewrites self-recursive tail `KCall` to `KLoop`. Matches the knormal-produced `KSeq(KCall, KLet(d, KVar "$ret", KUnit))` pattern; see the explicit rule.

**CFG IR (Milestone 2)**
- `cfg.ml` — CFG IR types: `instr`, `terminator`, `block`, `cfg_func`. Blocks carry a **guard chain** (`(cond_vreg, polarity) list`) from enclosing `TBranch`es; this is the source of truth for both liveness (implicit cond reads) and codegen (`execute if/unless` wrapping). `instr` includes `IArrSet`/`IArrSetStatic` for indexed stores — both are **side-effecting** (no vreg def, storage write) so DCE never removes them and local_cse never merges two writes to the same `(aid, k)` pair. `copy_prop` rewrites the val/idx operands through its map but leaves the storage id opaque.
- `cfg_build.ml` — lowers `kexpr` → CFG. Populates guard chains during lowering, not as a post-pass. `TBranch` terminators carry the merge label explicitly.
- `liveness.ml` — iterative backward dataflow with **guard-chain pinning**: every `cond_vreg` in a block's guard chain is treated as an implicit use of every instruction in that block. This is the correctness fix for the M2-specific trap where cond would otherwise be "dead" inside its own branches.
- `regalloc_cfg.ml` — interval-based linear scan over RPO linearization. Uses a dual-position encoding (`2*g+1` for both reads and same-instruction writes) to enforce the read-before-write constraint on `IBinOp`. Reserved vregs (`$ret`, `param_N`, `$arr_result`) are identity-mapped.
- `codegen_cfg.ml` — CFG-driven command emission. Structured DFS walk from entry. Guard chains compose into single-head `execute if … unless … run cmd` clauses (the "execute fold" win over the old nested `execute … run execute … run …` chains). Generates save/restore helper files for non-tail calls; macro helper files for dynamic array indexing.
- `codegen_helpers.ml` — pure command-string builders, no mutable state. Both the CFG codegen and (historically) the kexpr codegen imported from here.
- **Arm outlining (`MCAML_OUTLINE_ARMS=1`, prototype, opt-in)** — `codegen_cfg.ml` records each main-file line with its guard chain (`entry = Cmd of guards * cmd * hot | Mark`) and `assemble_output` either renders flat (default, byte-identical to before) or runs `outline_arms`: a maximal run of consecutive lines sharing a guard head moves into `<fname>__arm<N>.mcfunction` behind one `execute <common prefix> run function …` line, recursively, with the tested prefix stripped inside. Vanilla charges failed-guard lines against the chain limit, so a skipped k-line arm drops from k commands to 1; a taken one costs k+1. Arm files share the `$rN` scores, so no frame save. A run stays inline if it has < `MCAML_OUTLINE_MIN` (default 2) commands, contains `return ` (a `return` inside an arm file would only leave the arm and the parent would fall through — and it keeps TCO loop bodies, taken every iteration, inline), writes one of its own guard slots (defensive), or contains exactly one *hot* call (callee reaches this function per `Codegen.reaches_back` over `fn_table`: linear recursion, taken at every level). Two or more hot calls (tree recursion) stay eligible. `MCAML_OUTLINE_HOT=0` disables the hot rule for A/B. Markers adopt the next command's guards and never count, so the debug-info invariant holds. `sim/debug.py` folds `__arm<N>` frames into `f`; `Debuginfo.tidy_markers` clears the line in force after an arm dispatch. **tick_split interaction**: an arm file is atomic (`Tick_split.is_helper_file` — its caller resumes as soon as it returns, so a scheduled continuation inside it would run after the caller's later lines), and when cutting a caller an arm dispatch weighs 1 + its arm subtree, so the caller splits as its flat form would. Because arms can't be cut, `outline_arms` keeps runs with 2k > `Tick_split.budget () - 2` inline.

**Inliner (Milestone 3c)**
- `inline.ml` — `Inline.run` splices every ICall to a leaf callee into its caller, operating on a `(string, cfg_func) Hashtbl.t` populated by Phase 1. Leaf = zero `ICall` + zero `TTail` (so TCO'd self-loops are *not* leaves). Vreg renaming uses a per-event `$in<N>_` prefix; `$ret` and `$arr_result` are treated as reserved (not renamed), because knormal's call convention is `ICall(None, f, args); ICopy(d, $ret)` — the caller reads the return via `$ret` after the inlined body runs. Guards compose: cloned blocks inherit the caller block's guard chain. Size threshold: 30 instrs per leaf; growth cap: 3× caller's initial size.

**Loop pass (Milestone 4)**
- `dominators.ml` — iterative dataflow dominators over the CFG. Returns an `idom` array; `< 50` blocks per function so the simple worklist beats Lengauer-Tarjan in code size. `MCAML_DUMP_LOOPS=1` dumps results.
- `loop_detect.ml` — natural loop detection from idom + back-edges. For TCO'd self-recursive loops (the common case from `for_lift`/`tco`) the preheader is virtual: hoisted code lives in `cfg.preheader_instrs` and codegen splits the function into a wrapper file plus a `__body` file.
- `licm.ml` — hoists loop-invariant `IArrLitConst`/`IArrLitDyn` (the M1 stress-test win: `let a = [|...|]` no longer re-runs `data modify storage` per iteration). v1 restricts hoisting to no-vreg-dest instructions so regalloc doesn't need to know about the preheader. Single-init-per-aid is structurally guaranteed by knormal but checked defensively. An init is NOT hoisted if the loop can write that aid (a store in the body, or in any function a body `ICall` transitively reaches via `fn_table` — monomorphized array-param helpers write the caller's storage path; `IApply`/unknown callees count as writing everything) or if a body call can re-enter the function (the nested wrapper re-runs the preheader into the same storage); otherwise the write would persist into the next iteration. `MCAML_NO_LICM=1` toggles.
- `unroll.ml` — full unrolling of `for_lift`-synthesized counted helpers. Detects the canonical `if i < hi then body; tail self(i+1, ..)` shape, resolves `lo`/`hi` from the unique caller's IConst defs, and clones the body block N times with per-iteration `$un<k>_` prefix and `IConst($un<k>_<lv>, lo+k)` substitution for the loop var. Cap: `MCAML_UNROLL_LIMIT` (default 16). `MCAML_NO_UNROLL=1` toggles. **Renaming invariant**: only vregs *defined inside the body block* get the `$un<k>_` prefix. Vregs defined in the header/entry block (loop-invariant scalars carried in via `ICopy(k, param_N)`) are left alone so every per-iteration clone shares the same live value — renaming those would create undefined `$un0_k, $un1_k, …` slots. v1 only handles single-block bodies; multi-block unrolling is follow-up. **Post-unroll invariant**: the original body block is left in `cfg.blocks` with its stale `TTail` terminator and empty `preds`, so any reachability check (e.g. `main.ml`'s `has_self_tail`) MUST filter on `label = entry || preds <> []` — otherwise the stale TTail is mistaken for a live self-loop and `tick_guard` prepends a spurious budget guard to an already-unrolled helper, which then yields mid-body and corrupts any caller relying on the unrolled work completing.
- `sroa.ml` — promotes small non-escaping arrays whose every read AND write is static (`IArrGetStatic`/`IArrSetStatic`) to N independent vregs `<aid>_<k>`. Length cap: `MCAML_SROA_LIMIT` (default 16). Gates on at least one in-function static use AND on **cross-function escape**: `Sroa.run` receives the whole `fn_table` and disqualifies any aid that any other non-template function mentions, because for-loop-lifted helpers (after monomorphization) often share the same storage path with their caller — promoting one side while leaving the other reading raw storage would silently break the pipeline. `IArrLitConst→N IConst`, `IArrLitDyn→N ICopy`, `IArrGetStatic→ICopy`, `IArrSetStatic→ICopy(slot, val)`; the post-SROA M3a fixed point collapses the copy chains. `MCAML_NO_SROA=1` toggles.
- `strength_reduce.ml` (M4 follow-up) — induction-variable analysis + rewrite. Stage 1 detects basic IVs (`ICopy(lv, "param_N")` in the entry block, advanced by a constant step in some self-`TTail` latch). Stage 2 walks the loop body and classifies every vreg as `Inv` or `IvLin {iv; stride; base}`, surfacing derived IVs whose value is `iv*stride + base` for some basic IV and loop-invariant stride/base. Stage 3 rewrites each derived IV by minting a fresh `$ref_sr_<n>` carrier slot, materializing its initial value `param_<idx>*stride + base` into `cfg.preheader_instrs` (which the wrapper file emits once at function entry), replacing the per-iteration `IBinOp` with `ICopy(d, $ref_sr_n)`, and appending `$ref_sr_n += stride` before every self-`TTail`. Carriers and materialized stride/base temps both use the `$ref_*` prefix so regalloc/copy_prop/dce/liveness/inline/unroll all skip them — preheader temps live only in `preheader_instrs` (which regalloc does not walk) and would otherwise be renamed in the body's back-edge increment but not in the wrapper. Useful-uses filter drops derived IVs whose only consumers are *other* derived IVs we're rewriting (the matmul `k*cols` intermediate folded into `k*cols + j` is the canonical case). v1 scope: step=+1 basic IVs, single-defining-block derived chains, and TCO'd self-loops where `header = cfg.entry`. The latch increment's stride must survive the body: a stride that is a raw `param_N` (overwritten by any non-tail call in the body) is copied once into a preheader `$ref_sr_t<n>` temp. SR declines any function that may be re-entered while live (a non-tail `ICall` whose callee reaches it back over `fn_table`, or any `IApply`): carriers/temps are global slots the call frame does not save. `MCAML_NO_SR=1` toggles; `MCAML_DUMP_IV=1` dumps the analyzer table for every non-template function.
- `optimize.ml` — drives both fixed points: M3a → loop_pass (LICM → strength_reduce → unroll → SROA) → second M3a. Templates skip everything; the loop pass also threads `fn_table` to the unroller for caller-side constant resolution. SR runs *before* unroll so hand-written tail-recursive loops the unroller declines (matmul-style `if i >= hi then exit else recurse`) still get their per-iteration index multiplies replaced by carrier increments; `for_lift`-emitted loops (which the unroller can fully clone) have no derived IVs in this codebase, so SR is a no-op there and unroll fires unaffected.
- `const_fold.ml` (M4 amendment) — when `IArrGet`'s index resolves to a known constant, rewrites to `IArrGetStatic`. This is the bridge from unrolling (which materializes `loop_var` as an `IConst`) to SROA's static-only access requirement.
- `codegen_helpers.ml` (SR amendment) — `cmd_score_binop` now elides the leading `d := v1` self-copy when `d = v1`, so the SR-emitted `IBinOp(carrier, Add, carrier, stride)` increment lowers to a single `scoreboard players operation carrier += stride` instead of two commands. Saves one command per increment per iteration; mechanically correct because regalloc never produces `IBinOp(d, op, v1, v2)` with `d = v2 ≠ v1` (its dual-position encoding gives v1/v2 reads and the d write disjoint slot lifetimes).

**Mutual tail calls (PRODUCTION_PLAN 3a)**
- `mutual_tail.ml` — Phase 3, after optimize + `Closure_spec.check_hot_loop`, before regalloc (`Codegen.compile_cfg_to_files`): a call in tail position (`ICall(None|Some $ret, g, args)` followed only by markers / `$ret` copies, then `TRet` or a jump chain of empty blocks to `TRet`) to another known non-template function becomes `TTail (g, args)`, lowered like a self tail call (`param_i := arg_i; return run function mcaml:g`): no `_callN` helper, no `mcaml:stk` frame, constant stack depth for even/odd. So from Phase 3 on, `TTail` is NOT always a self loop — every self-loop consumer (LICM, SR, unroll, dominators, tick_guard's `has_self_tail`) must keep its `f = cfg.fname` check, and every Phase-3 scan of OTHER functions' call sites must treat a cross-function `TTail (g, args)` as a call of `g` (Phase 3 often reaches a caller before its callee: `Unroll.collect_call_sites` reads both, else a tail-position `for` loop stops unrolling; `Codegen.reaches_back` follows both). Phase-2 passes (inline, closure_spec, monomorphize) and the pre-Phase-3 scans in main.ml (`compute_entry_info`, deadval) run before the rewrite. Declined: self calls (TCO's job), callers with a reachable self `TTail` (tick_guard's `$tick_iters` reset sits at the end of their entry file and needs the natural exit), and `~epilogue` callers (dyn-heap public entries: the §4.4 arena reset is appended to their file). `MCAML_NO_MUTUAL_TAIL=1` restores the old output byte-for-byte; deliberately not implied by `MCAML_O0` (like TCO it decides whether deep recursion fits the chain at all). Canary: `test_mutual_tail.mcaml` / `test_mutual_tail_heap.mcaml` via `tools/sim_check_mutual_tail.py`.

**Driver**
- `codegen.ml` — split into `compile_def_to_cfg` (AST → cfg_func) and `compile_cfg_to_files` (optimize → regalloc → codegen_cfg). Legacy `compile_def` still exists as a convenience wrapper.
- `main.ml` — three-phase driver: build cfg table, run `Inline.run`, emit. Reads stdin, writes `.mcfunction` files in source order. `MCAML_DUMP_CFG=1` dumps post-regalloc CFG; `MCAML_NO_INLINE=1` skips Phase 2.
- `dfe.ml` — entry points + dead-function elimination (4a). Off unless an entry set is given: `-e f[,g]` / `--entry f` / `--entry=f` (repeatable), `MCAML_ENTRIES=f,g`, or `pub fun f` in the **top-level** file (`pub` in an `include`d file is ignored with a stderr note, so a library can't prune its includer). **`pub` is a reserved keyword** — it can no longer be used as an identifier. The parser records `(name, loc of pub)` in `Ast.pub_funs`; the AST is unchanged. All options are parsed once by `cli.ml`; a missing option value or an entry list naming no function (`-e ''`, `-e ' , '`, `MCAML_ENTRIES=' , '`) is an error (`MCAML_ENTRIES=` empty = unset). Each entry must be a user function with its own file (unknown names and array/function-param templates are errors). `reachable_functions` walks the post-Phase-2 table (ICall/TTail/IClosureMake targets, `function mcaml:` literals in `cmd!`) and restricts dead-val elimination and the `apply` dispatch shapes to the survivors; after dedupe (before `Layout.finalize`) `sweep_files` keeps only files reachable from the entries + `__globals_init` through `function mcaml:` tokens; `check_consistent` rejects a kept file whose owner (`Layout.owner`: codegen provenance, conts inherit the parent's) was judged dead, and asserts no kept file references a missing file (cmd! literals exempt). Phase 3 and `compute_entry_info` still see every function, so each kept file is byte-identical to the unpruned build's (only `__globals_init`/`apply` shrink). **Known limitation:** a declared entry that a pruned function calls is not "public" to `compute_entry_info`, so it gets no dyn-heap end-of-invocation reset (`-e g` with a dropped caller f: `$objpool_next` grows 2, 4, 6, … per call) — same as invoking g in the unpruned build; open decision. Tested by `tools/test_dfe.py` (run from `verify_canary.py`; `--full` adds a corpus-wide sweep).
- `layout.ml` — `MCAML_NESTED_FILES=1` (opt-in) nested datapack layout, applied by `Layout.finalize` between dedupe and `write_files`; identity when the flag is off. Every earlier pass keeps flat file names (they are also dedupe keys and `$tick_iters_<file>` holder suffixes), so the flag-off build is byte-identical by construction. The nested path is the flat name with each compiler-introduced separator turned into `/`: `<f>_call<N>`→`<f>/call<N>`, `<f>__body`→`<f>/body`, `<f>__arm<N>`→`<f>/arm<N>` (arms stay flat in the function's folder — outliner numbering is per function, so no arm-in-arm nesting), `<file>__cont<N>`→`<path of file>/cont<N>`, tick_guard's `<file>__yield`→`<path of file>/yield`, a lifted/specialized function `<src>__<rest>` (`__for<N>`, `__lam<N>`, monomorphized `__<aids>`; `<src>` = longest user function it extends) → `<src>/<rest>`, every shared runtime helper (`cons_head`/`cons_tail`, `obj_tag`/`obj_f<k>`, pool and per-aid `<aid>_get`/`_set` incl. `__g_<val>_get`, `region_truncate_*`/`region_walker_list_*`, `apply`, `apply_dispatch_<k>`) → `rt/<name>`; user functions and `__globals_init` stay at the root. Classification is by provenance, not name parsing: `register_function_files` (main.ml, right after each function's codegen) sees exactly that function's files — `fname` or `fname`+private suffix, anything else is shared; main.ml registers `__globals_init` (root) and the apply files (shared) explicitly; conts and yield files are the only files `finalize` meets unregistered (an unclassifiable file is an internal error). `function mcaml:NAME` tokens (plain, `with storage`, `return run`, `schedule`) are rewritten through the same table — safe because function names are never macro-substituted. Under the flag the user function name `rt` is reserved, and a flat name registered with two paths fails the compile: a user function named e.g. `cons_head` or `f_call1` shares one file with the compiler helper of that name in the flat layout (dedupe silently keeps one — pre-existing, still unguarded when the flag is off). `sim/layout.py` is the inverse (`unnest(path)`, `files(outdir)` flat→path, and a `python3 sim/layout.py SRC DST` normalizer).
- `mcfmt.ml` + `fmt/mcamlfmt.ml` — source formatter (6f). `_build/default/fmt/mcamlfmt.exe FILE` prints, `--write` rewrites, `--check` exits 1 if unformatted, `--verify` checks the guarantees. Parses with the ordinary Lexer/Parser — comments come from a lexer side channel (`Lexer.record_comments`/`Lexer.comments`, off in the compiler, so tokens and output are unchanged) — and pretty-prints the AST with precedence-correct parens; `Loc` anchors plus the token stream recover the surface forms the AST erases (`|>`, unary `-`/`~-.`, destructuring `let`, `[a; b]`) and place comments: each comment re-attaches at the next line-break point (statement, let body, branch, `else`, match arm, element, definition) whose item starts after it; a comment with code before it on its line stays at that line's end. `include` lines are kept as top-level items (inside a definition: refused). Style (2-space indent, 80 cols, `let … in` ends its line, one statement per line, blank lines kept/collapsed) is documented at the top of mcfmt.ml. Gate: `tools/verify_fmt.py` (run by verify_canary.py) — over every git-tracked `.mcaml`: idempotent, compiles byte-identical to the original, same comment multiset, same AST, plus a 150-variant comment fuzz; `test/test_fmt.ml` adds a random-AST round trip and parse-trap pins. The repo's own sources are not formatted.
- `lsp/` — language server (`_build/default/lsp/mcaml_lsp.exe`, PRODUCTION_PLAN 6d; LSP over stdio, hand-rolled JSON-RPC on yojson in `mcaml_lsp.yojson.ml`; without yojson `lsp/dune`'s `select` builds `mcaml_lsp.stub.ml`, which exits 2, and `tools/test_lsp.py` SKIPs unless `MCAML_REQUIRE_LSP=1`, as CI sets). `analysis.ml` replays main.ml's front end per edit — include → … → `type_fun_def` → zonk → `Knormal.seed_ref_env` + `Codegen.compile_def_to_cfg` per def (CFGs discarded; no whole-program passes, which only raise internal errors, and no codegen, so it cannot change output). **When the front-end sequence in main.ml changes, mirror it here.** Global vals go through `Global_vals.collect` (shared with main.ml). Errors become diagnostics via `Srcloc.loc_of_exn`. Identifier positions come from a `Lexer.read` wrapper keyed by the PHYSICAL identity of each ID token's string (the parser stores that very string in `Var`/`Let`/params/`PVar`); walking the parsed and alpha-renamed programs side by side maps each occurrence to its alpha name (definition = binder with the same alpha name; hover type from `Typing_core.on_bind`, a no-op hook outside the server, rendered before zonk, or `fun_sigs`). Analysis positions are bytes; the server negotiates `positionEncoding: utf-8` or converts UTF-16 both ways, and sanitizes every outgoing string to valid UTF-8. Re-analysis in one process relies on the `reset` functions of `Srcloc`, `Alpha`, `Partial_app`, `For_lift`, `Typing` and `Knormal` — a new front-end global table needs a reset there too. Client: `tools/vscode-mcaml` (`extension.js`, `mcaml.server.path`). Tested by `tools/test_lsp.py` (run from `verify_canary.py`; `MCAML_LSP=<exe>` overrides the server).
- `dev_trace/tracer.ml` — dev-only pipeline X-ray executable (`_build/default/dev_trace/tracer.exe < prog.mcaml`): mirrors main.ml's pass sequence but dumps the full IR at every stage boundary (raw AST → alpha → partial_app → for_lift → typing table → kexpr/tco → CFG per phase → tick_split/tick_guard). It duplicates the driver call sequence BY HAND — when adding a pass to main.ml, add it here too or the trace lies. Scope stops at Tick_guard: main.ml's driver-level file post-processing (globals-init/apply-dispatch synthesis, deadval filtering, tick-budget exit resets, the `Layout` nesting) is deliberately not mirrored; use `./mcaml`'s real output for final files. Its `trace.txt` output is gitignored.

## Build & run

Dune project. All OCaml sources live in `src/` (one `.mli` per `.ml`).
Interfaces are CURATED, not inferred dumps (narrowed 2026-07-09): an
`.mli` exports only what other modules — `src/` or `test/` — actually
consume; helpers stay private. When new cross-module code needs a
symbol, add just that one `val` (run `ocamlc -i` to print the full
signature and copy the line out of it; don't paste the whole dump).
The exceptions are the generated `parser.mli`/`lexer.mli` and
`main.mli`, which stay as-is. `src/`
builds as library `mcaml` (`(wrapped false)`, so module names are
unchanged: `Cfg`, `Const_fold`, …) plus a thin `main` executable that
links it — the split exists so `test/` can link the compiler modules;
narrowing an `.mli` therefore narrows what tests can see, so tests
count as consumers when deciding what to export.
Build artifacts stay under `_build/` — never commit `.cmi`/`.cmo` next
to the sources. Rebuild:

```
cd /Users/alexmok/MCaml
dune build          # builds _build/default/src/main.exe; ./mcaml is a symlink to it
```

Dune resolves module ordering automatically — no hand-maintained module
list. The checked-in `src/lexer.ml` / `src/parser.ml` / `src/parser.mli`
are compiled as plain modules; when `lexer.mll` or `parser.mly` change,
regenerate them manually first:

```
cd src
ocamllex lexer.mll                                   # regenerate lexer.ml
menhir parser.mly                                    # regenerate parser.ml/.mli
```

The `dune` file uses `(flags (-g))` (no `:standard`) so warnings match
plain `ocamlc` defaults instead of dune's fatal dev-profile set.

Refactor gate: `python3 tools/verify_canary.py` compiles the test
suites, runs their sim checkers, and prints a sha256 canary hash per
build (into a private temp folder per run, so several worktrees can run
it at once; `MCAML_CANARY_DIR=<dir>` builds there and keeps the output) — compare across commits to prove a change is byte-identical.
For output-preserving changes also run `python3 tools/verify_identical.py
[--base REV] [--env K=V]`: it builds REV (default HEAD) in a temporary
worktree and compares every repo `.mcaml` (alone and with lib/math, opt
and O0 — 224 compiles) against the working-tree build: same exit codes,
byte-identical files for successful compiles. `--new-env K=V` applies a
variable to the working-tree build only and `--strip-comments` drops its
`#` lines, which together check the debug-info invariant. `--unnest`
normalizes the working-tree build back to flat names first, so
`--new-env MCAML_NESTED_FILES=1 --unnest` checks that the nested layout
changes nothing but file names (a dangling reference counts as a
mismatch). `verify_canary.py` finds files recursively, so
`MCAML_NESTED_FILES=1 python3 tools/verify_canary.py` runs every suite
and debugger session against the nested layout; checkers that list files
use `sim/layout.py`'s `files()` so they see flat names in either layout.

CI: `.github/workflows/ci.yml` (GitHub Actions, job `gate`) runs on every
push and on pull requests into `main`: build, `mcaml.opam` in sync with
`dune-project`, checked-in `lexer.ml`/`parser.ml(i)` byte-identical to a
fresh ocamllex/menhir run (CI pins OCaml 5.4.1 and menhir 20260209 for
this — bump both there when regenerating with newer tools), `dune test`,
then `verify_canary.py` five times: default, `MCAML_OUTLINE_ARMS=1`,
`MCAML_NESTED_FILES=1`, both, and `MCAML_O0=1`. Checks that assert an
optimization *fired* (the regression suite's SR-carrier and unroll-shape
checks) print `SKIP` when that pass is disabled; checks that pin one
build's exact commands (chain-limit boundaries) compile with the layout
and optimizer flags stripped; the debugger's stepi check reads the
expected command from the build it compiled. Output-preserving gates that need a
base revision (`verify_identical.py`, `verify_sim.py`) are not in CI,
because a deliberate output or sim change legitimately fails them; run
them locally as before.

Differential fuzzer (`tools/fuzz/`, PRODUCTION_PLAN 5a): `gen.py`
generates seed-deterministic well-typed programs (ints/bools, lets, tail
and non-tail calls, fuel/mutual/structural recursion, tail loops with
derived-IV indexes, for loops, refs, local/global arrays and matrices
incl. array params, ADTs + match, records/tuples/lists, lambdas and
partial application, Q16.16 floats); `fuzz.py` compiles each under every
`fuzz.CONFIGS` build (default, O0, each `MCAML_NO_*`, outline arms,
nested layout, debug info), runs every entry in sim.py and compares
`$ret`, `say` output and global arrays against `oracle.py` (a Python
reference evaluator: int32 wrap, floor `/` `%`, strict `&&`/`||`), and
checks the debug-info / `MCAML_NO_LOCS` byte-identity invariants.
Findings are shrunk (`shrink.py`) into `<out>/<kind>-<seed>.mcaml` +
`.txt`; `--seed S --count N [--time T] --jobs J --out DIR`, `--print S`
shows a program. The generator stays inside documented limits (refs and
local arrays only in non-reentrant functions, bounded recursion, no
closures in data) — a type error on a generated program is a generator
bug unless it names a compiler-synthesized function. Fixed-bug repros go
in `tools/fuzz/regress/*.mcaml` with `(* expect: f(a, b, c) ret=N [say=…] *)`
lines, checked under every config by `fuzz.py --regress`;
`verify_canary.py` runs that plus a fixed-seed smoke run (~10 s).
`MCAML_BIN` points the fuzzer at another compiler binary.

Unit tests: alcotest suites in `test/` (the repo's only external dep,
test-only — `opam install alcotest`), run with `dune test`. Tranche 1
covers `const_fold` floor-division parity, `codegen_helpers` golden
command strings, `dominators`/`loop_detect` on hand-built CFGs, and
the `liveness` guard-chain pinning invariant. Tranche 2 (5c) adds
invariant suites for regalloc (interference vs pre-alloc liveness,
reserved identity, IBinOp read-before-write, 300 random diamonds),
dce/local_cse/copy_prop, unroll (renaming, stale body), sroa (escape
gate), strength_reduce (`$ref_sr_` carriers, global counter,
multi-latch poison) and closure_spec. `test/cfg_fixtures.ml`
builds fixture CFGs and enforces the label-equals-array-index and
populated-`preds` invariants the analyses rely on (`copy_func`,
`table_of`, `all_instrs`, `preds_consistent` helpers).

Invoke:

```
./mcaml -o build < scripts/tests/test_full.mcaml   # writes .mcfunction files to build/
./mcaml scripts/tests/test_full.mcaml -o build    # positional input file: diagnostics name the file,
                                             # includes resolve against its directory
MCAML_OUT=build ./mcaml < …                  # env var alternative
./mcaml < …                                  # no flag → files land in cwd (legacy)
MCAML_DUMP_CFG=1 ./mcaml < …                 # stderr shows post-regalloc CFG + emitted commands
MCAML_NO_INLINE=1 ./mcaml < …                # skip Phase 2 (leaf inliner) for A/B
MCAML_NO_M3A=1 ./mcaml < …                   # M3a: skip const_fold/copy_prop/local_cse/dce fixed point (both sweeps)
MCAML_NO_LICM=1 ./mcaml < …                  # M4: skip LICM hoisting
MCAML_NO_SR=1 ./mcaml < …                    # SR: skip strength-reduction rewrite
MCAML_NO_UNROLL=1 ./mcaml < …                # M4: skip loop unrolling
MCAML_NO_SROA=1 ./mcaml < …                  # M4: skip array→scalar promotion
MCAML_NO_DEADVAL=1 ./mcaml < …               # skip dead global-val elimination (unreferenced vals dropped
                                             # from __globals_init; static-only vals lose their _get file)
MCAML_O0=1 ./mcaml < …                       # unoptimized baseline: implies ALL seven MCAML_NO_* pass flags above.
                                             # Monomorphize (required for array params), tick_split, and tick_guard
                                             # still run — those are correctness mechanisms, not optimizations.
                                             # Implemented as Cfg.pass_disabled, which every pass flag reads through.
MCAML_DEBUG_INFO=1 ./mcaml < …              # emit `# file:line` source-marker comments in .mcfunction output
                                             # (otherwise byte-identical to a default build — canary-checked)
MCAML_NO_LOCS=1 ./mcaml < …                 # strip source locations after parsing (diagnostics lose
                                             # file:line:col; output must be byte-identical — canary-checked)
MCAML_DUMP_LOOPS=1 ./mcaml < …               # stderr dumps idom + detected loops
MCAML_DUMP_IV=1 ./mcaml < …                  # SR §1 stage 1: basic induction variables per function
MCAML_UNROLL_LIMIT=N ./mcaml < …             # max unroll trip count (default 16)
MCAML_SROA_LIMIT=N ./mcaml < …               # max promoted array length (default 16)
MCAML_NO_TICK_SPLIT=1 ./mcaml < …            # Phase 4: skip straight-line file splitting
MCAML_NO_TICK_GUARD=1 ./mcaml < …            # Phase 5: skip per-iteration loop guard
MCAML_NO_MUTUAL_TAIL=1 ./mcaml < …           # 3a: keep tail calls to other functions as ordinary calls
MCAML_OUTLINE_ARMS=1 ./mcaml < …             # prototype: move guarded if-arms into <fname>__arm<N> files
./mcaml -e main,step < …                     # entry set: drop functions/files/vals unreachable from main, step
                                             # (also --entry f, MCAML_ENTRIES=f,g, or `pub fun f` in the source)
MCAML_NESTED_FILES=1 ./mcaml < …             # nested layout: helpers in <fname>/… folders, runtime helpers in rt/…
                                             # (only file names and function references change — see layout.ml)
MCAML_TICK_BUDGET=N ./mcaml < …              # split threshold per file (default 50000)
MCAML_TICK_COMMANDS=N ./mcaml < …            # per-tick command budget for tick_guard (default 60000);
                                             # each guarded loop's iter limit = N / its per-iter body cost
MCAML_LOOP_ITER_LIMIT=N ./mcaml < …          # legacy override: uniform per-tick iteration limit for every
                                             # guarded loop, ignoring per-iter cost
```

The driver accepts `-o <dir>` (or the `MCAML_OUT` env var) to pick an
output directory; it `mkdir -p`'s the dir if missing. Default is cwd so
the `/tmp/mcaml_out` test harness (which loads sims + sources from the
same dir) keeps working unchanged — use `-o build` when compiling from
the project root to keep generated files out of the source tree.

## Runtime conventions

- Objective name: `vars` (hardcoded as `obj_name` in `codegen_helpers.ml`).
- Physical slots: `$r0`, `$r1`, … minted by regalloc, per-function pool.
- Return slot: `$ret`. **Caveat**: every function writes `$ret` on exit (unit-returning for_lift helpers write `0`), so the slot is only valid for the immediate next command in the caller — safe for synchronous call chains, *unsafe* across tick boundaries. A TCO'd loop whose scheduled continuations resume on later ticks will clobber `$ret` on every natural exit, overwriting whatever the original caller wrote. When a result must survive across tick boundaries, bind it to a ref (`let result = ref 0 in … ; result := expr; !result`) and read `$ref_result_<N>` directly — refs lower to reserved-namespace scoreboard slots that no function touches except via explicit user code. The demo in `scripts/demos/demo_classifier.mcaml` shows the pattern.
- Call params: `param_0`, `param_1`, ….
- Tick budget slots: `$tick_iters_<fname>` — one counter per `tick_guard`-instrumented self-loop. Per-loop (not one shared counter) is a correctness requirement for nested loops: with a shared counter, the outer loop's iterations bump the inner loop's budget too, so the inner loop yields spuriously mid-iteration and leaves the outer's accumulator with a partial sum (MineTorch stage 9 hit exactly this in the MNIST matmul). The guard is two commands per iteration — `scoreboard players add $tick_iters_<t> vars 1` and `execute if score $tick_iters_<t> vars matches <N>.. run return run function mcaml:<t>__yield` — and `<t>__yield` resets the counter and `schedule`s `<t>` for the next tick. The per-loop iteration limit is `MCAML_TICK_COMMANDS / (body_cost + 2)` (per-function body cost via `Cost.estimate_block`); `MCAML_LOOP_ITER_LIMIT` is a legacy uniform override. `main.ml`'s `has_self_tail` check must filter on reachable blocks only (`Cfg.block_is_reachable`) so the unroller's stale dead `TTail` doesn't cause a guard to be prepended to a fully-unrolled helper. Without this filter, every call to such a helper bumps its counter and may yield mid-body, corrupting the caller. The counter is also reset to 0 on the natural-exit path (a trailing `scoreboard players set $tick_iters_<target> vars 0` appended to the guarded entry file, pre-tick_split) so a later invocation of the same loop never inherits a stale budget and yields prematurely — the budget is per-invocation.
- Array scratch slot: `$arr_result` — used by macro getters, reserved. Parallel: `$arr_set_val` — used by per-aid macro setters (`<id>_set.mcfunction`) to pass the value-to-store without macro-substituting a scoreboard read; also reserved.
- Function dispatch: `function mcaml:<name>`. Under `MCAML_NESTED_FILES=1` helper files live in folders and are called by path — `function mcaml:fib/call1`, `mcaml:main/for3/arm2`, `mcaml:rt/cons_head`, `schedule function mcaml:dot/body/cont1 1t`; user entry points, `init` and `__globals_init` keep their root names. The names below are the flat (default) ones; `layout.ml` maps each.
- Array storage: `storage mcaml:heap <aid>` where `<aid>` is a compile-time string like `arr3`.
- Frame stack for non-tail calls: `storage mcaml:stk frames` — an NBT list; each frame is a compound `{r0: …, r1: …, …}`.
- Macro getter path: `storage mcaml:tmp args.idx` is the index passed to `function mcaml:<aid>_get with storage mcaml:tmp args`.
- Integer `/` and `%` are **floor** semantics (floorDiv/floorMod, `-7 / 2 = -4`, `-7 % 3 = 2`), matching vanilla scoreboard `/=`/`%=` as measured in-game 2026-07-07 — NOT OCaml's truncating operators. `const_fold.ml` (including the FMult/FDiv internal divisions) and `sim.py` implement the same; `scripts/tests/mc_test_suite.mcaml` t04/t05, t07/t08, t61/t62 pin fold/runtime parity.
- Booleans are integers 0/1; `if` compares against `matches 1`.
- Comparison binops use `execute store success score … if score …`; `Neq` uses `unless score … =`.
- `And`/`Or` compile to scoreboard `<` (min) / `>` (max) — correct for 0/1 operands.
- Tail recursion compiles to `return run function mcaml:<self>` after rewriting `param_N`. The `return run` (MC 1.20.5+) is load-bearing, not style: a bare `function` dispatch would resume THIS file's remaining lines when the callee returns — the other match arms / merge blocks after the tail call, guarded by cond slots the callee just clobbered (TTail has no save/restore helper by design). Optimized builds historically survived this fallthrough only because their exit arms happened to be idempotent under re-execution; `MCAML_NO_M3A=1` builds miscompiled (count_leaves_tco returned 2 instead of 5) until the `return run` fix landed 2026-07-08. Non-tail direct calls (zero live slots) are safe without it: liveness's guard-chain pinning forces any guarded call with guarded successors through the save/restore helper path.
- Non-tail calls generate a per-call-site helper file `<fname>_callN.mcfunction` that saves `$r0..$r{slot_count-1}` to a storage frame, makes the call, restores, pops the frame. The caller emits a single `function mcaml:<fname>_callN` line (guard-wrappable).

## Test programs

- `scripts/tests/test_all.mcaml` — arith, in_range, classify, fib, sum_to, driver (covers arithmetic, booleans, branches, TCO, non-tail calls).
- `scripts/tests/stress_nested_if.mcaml` — regression test for the KIf cond liveness trap; nested conditionals with many locals in each branch.
- `scripts/tests/test_arr_set.mcaml` — indexed-store regression: static set, dynamic for-loop set, read-modify-write (`a[i] := a[i] + 1`), matrix set. Covers the full IArrSet end-to-end path.
- `scripts/tests/primitives_v1.mcaml` — stage-1 microGPT primitives: `dot`, `vec_add_into`, `vec_scale_into` (all N=4) plus per-input driver functions. Cross-validated against `primitives_ref.py` via `test_primitives_v1.py`.
- `scripts/demos/feature_tour.mcaml` — whirlwind tour of the language surface (floor arith, TCO, closures/HOFs, ADTs+match, records/tuples/lists, arrays/matrices/monomorphized array params, Q16.16 floats). Entry `tour` tellraws each section and returns checksum 6509; every section is also callable standalone.
- `scripts/demos/demo_classifier.mcaml` — representative end-to-end pipeline: 3-class integer classifier built from the primitives, 500-iter batch loop over 4 samples. Exercises both tick mechanisms (`tick_guard` via the loop; compile with `MCAML_LOOP_ITER_LIMIT=30`) and demonstrates the cross-tick ref pattern for the final result.
- `scripts/tests/test_core.mcaml`, `test_fib.mcaml`, `test_fib_tco.mcaml`, `test_tco.mcaml`, `debug_ret.mcaml` — smaller single-feature smoke tests.
- `/tmp/mcaml_out/` — working directory for test artifacts, simulators (`sim.py`, `arrsim.py`, `nested_sim.py`, `stress_run.py`), and stress/array test sources.

## Simulator

Canonical location: `sim/sim.py` (checked into this repo). Copied to `/tmp/mcaml_out/sim.py` at test time by MineTorch's `validation/_harness.py` (`ensure_sim()`). A Python model of the Minecraft command subset that MCaml emits: `scoreboard players set/operation`, `execute if/unless score … matches N`, `execute store success/result`, `function mcaml:<name> [with storage …]`, `data modify storage …`, macro substitution (`$(key)`), `return 0`, `return run <cmd>` (TTail dispatch and the tick_guard yield). Used by every test suite to verify `$ret` values and `say` outputs without running actual Minecraft.

**Measured semantics (26.3 server, 2026-12-08; pinned by `tools/test_sim_semantics.py` over `verify/tests/sim_semantics/`, re-measured by `verify/diff_server.py semantics [--record]`):** NBT paths follow vanilla — reads never create, an out-of-range index or missing key makes `data get` fail (its store writes 0), negative indices count from the end, writes create missing compound children but never list elements (an out-of-range store changes nothing); `data modify` that changes nothing fails. Function results: `return N`/`return fail`/`return run X` feed `execute store … run function`; a function that runs off its end stores nothing. A call to a missing function, a macro function without `with`, or `with storage` lacking a `$(key)` fails before the callee starts (no charge). Entities: `World.entities` (default empty = today's flat test world) is a list of `sim.Entity` (type, tags, pos, name); `summon`/`kill`/`tag` update it, selectors (`@e @s @p @a @r @n` with type/tag/name/limit/sort/distance/x/y/z) pick from it in spawn order, and `execute as/at/positioned/rotated/facing/summon/on/if entity` fork per source with `@s`/`~` rebound (`World.executor`/`World.position`); approximations: `@r`/sort=random take list order, `^` = `~`, `on` finds nothing, unsupported selector arguments or score holders keep the old no-op behaviour.

**Execution model (parse once):** each command line is compiled on first load into a closure `op(world, depth, macros) -> int|None`, cached by text (macro lines per substituted text); function files are cached and re-validated by mtime/size once per top-level run; storage paths are parsed once. The compile step mirrors the original text interpreter case for case and in the same pattern order — keep it that way, since overlapping patterns resolve by order. Ops look `run_function` up as a module global at call time (harnesses wrap it). ~2.1M commands/s on the stress suite (was ~170k with per-execution regex parsing). **Gate for any sim.py change:** `python3 tools/verify_sim.py [--base REV] [--quick]` loads REV's `sim/sim.py` as a reference and requires identical behaviour on (1) every canary checker run in-process (stdout, exit, world state after each top-level run), (2) a generated command corpus covering every modelled command form over edge-case operands, and (3) a sweep running every function of every compilable repo program from a fresh world; crashes count as mismatches. It also prints the speedup. A deliberate semantic change to the sim needs `--base` set past it (or a note in the commit explaining the expected DIFFs).

`sim.TRACE` is an optional tracer hook (None by default — ordinary runs take the untraced path); `sim.load_annotated` pairs each command with the `# file:line` marker above it; `World.scheduled` records `schedule` targets (still not run by the sim itself). **maxCommandChainLength emulation** (calibrated on a vanilla 26.3 server 2026-12-08, MANUAL_TEST.md step 8): 1 per function invocation (top-level run included; the `function` line itself is free), 1 per execute subcommand (`if`/`unless`/`store`, charged even after an earlier condition failed), 1 for the terminal command when reached (`return <n>`, `run`/`return run` and `#` lines free) — e.g. `execute if A unless B run cmd` costs 3 taken, 2 skipped; per-form costs pinned by `verify/tests/chain_cost/` and re-measurable with `verify/diff_server.py chain-cases` / `chain`; the count restarts at each top-level `run_function` (depth 0); past `World.chain_limit` the rest of the chain is dropped (raised *before* the overrunning command, so the world is the state after the last command that fit — vanilla's state too; there is no rollback), a warning goes to stderr and the run is appended to `World.chain_aborts` with its call `stack` (file names, outermost first) and the dropped `command`. `sim/debug.py` stops just before the overrunning command with the call stack intact; resuming drops the chain. Default limit = the packer's 10,000,000 (`CHAIN_LIMIT_PACK_DEFAULT`); `MCAML_SIM_CHAIN_LIMIT=65536` emulates a stock vanilla world (0 = unlimited); `sim/debug.py --chain-limit N`. Server and sim agree exactly on compiled programs (test_all `driver(10)` 6786; graph `bfs_step` 67653, which is why it froze at vanilla's 65536 — the old one-per-line model said 6001). Forking chains (`execute as/at @e…`) charge each subcommand once and each terminal run 1; a call that cannot start (missing function or macro arguments) costs 0. At 65536 the two stress suites already exceed the limit. Tested by `tools/test_sim_chain_limit.py` (run from `verify_canary.py`).

**Step debugger** — `python3 sim/debug.py <outdir> <fn> [ARG…] [--no-debuginfo]` (6b): gdb-style `break FILE:LINE|LINE|FN`, `run`/`start`, `continue`/`step`/`next`/`finish`/`stepi`, `bt`/`frame`/`up`/`down`, `print NAME|$rN|!ref`, `info locals`, `list`, `scores`, and reverse execution (`reverse-step`/`-next`/`-finish`/`-continue`/`-stepi`, short `rs`/`rn`/`rf`/`rc`/`rsi`). Reverse works by **deterministic replay**, not undo: every trace event (line or function exit) is numbered, and a reverse command re-runs the program silently from the start — once to find the target event (last matching one before the current), once to stop there — so it costs up to two full re-runs (~3 s per 400k commands). This relies on sim.py staying deterministic (no randomness, clocks or set/hash ordering): keep it that way. The logical frame stack is maintained incrementally by the enter/exit hooks (rebuilding it per line made tracing 40x slower on deep recursion); `sim.load_annotated` is cached per path. Reads commands from stdin (scriptable). Needs a `MCAML_DEBUG_INFO=1` build; source names come from `debuginfo.json`. A stop point is the first command after a marker whose `execute if/unless` guards pass. Frames are logical: `f_callN`/`f__body`/`f__contN`/`f__armN` (or `f/call1`, `f/body`, … in a nested build — `base_fn` unnests first, since `debuginfo.json` keys are flat function names; `break FN` and the entry argument take flat names in either layout) fold into `f`, and a `return run function` tail call replaces its frame. Caller-frame variables come from the slots the `f_callN` helper saved on `mcaml:stk frames`. `schedule … 1t` is replayed as later ticks. Lines holding only a value atom have no marker and can't take a breakpoint (see PRODUCTION_PLAN 1a). Tested by `tools/test_debugger.py` (run from `verify_canary.py`).

**VS Code debug adapter (6c)** — `sim/dap.py` speaks DAP on stdio over the same engine: `DapDebugger` subclasses `debug.Debugger`, turning `out()` into `output` events and `stop(kind=…)` into `stopped` events (`breakpoint`/`function breakpoint`/`step`/`entry`, and `exception` "Chain limit reached" for a maxCommandChainLength overrun), then serves requests from inside the stop (single-threaded; no `pause`). Launch takes `function`, `args`, `outDir` and/or `program` (compiled with `MCAML_DEBUG_INFO=1` first), `chainLimit`, `env`, `stopOnEntry`, `noDebugInfo`, `cwd`. stepBack/reverseContinue raise the engine's `_Restart` (replay). Contributed as debug type `mcaml` by `tools/vscode-mcaml` (adapter at `../../sim/dap.py`, so load the extension from the repo). Tested by `tools/test_dap.py` (run from `verify_canary.py`); stdout must carry only DAP frames (`main()` redirects `sys.stdout` to stderr).

**REPL** — `python3 tools/repl.py [--include FILE …] [--chain-limit N] [--max-ticks N]` (6e): top-level `fun`/`val`/`type`/`include` inputs accumulate (a failing one is not added; same-name redefinition replaces in place); any other input becomes the body of a synthetic `fun __repl_eval () = …` (header on its own line, so columns survive), the whole program is recompiled with `./mcaml` into a temp dir and run in `sim.py` in a child process (fresh world, `__globals_init` first; `say`/`tellraw` printed; scheduled ticks replayed up to `--max-ticks`; chain limit per tick, default sim's). The result type comes from a second compile annotated `: unit` (success = unit, else the "declared return type unit does not match body type T" message names T): int/bool/float print as values, heap types print `<not shown>`. Diagnostics in REPL input are re-pointed to `<input N>:line:col`. Multi-line input continues on a parse error at end of input or while the next line is indented / starts with `|`; blank line or `;;` submits. `:load FILE`, `:defs`, `:reset`, `:type EXPR`, `:quit`; non-TTY stdin is scriptable. Pure tooling (no compiler change). Tested by `tools/test_repl.py` (run from `verify_canary.py`).

## Datapack packaging

Host-side tooling that wraps a flat `-o build/` directory into a loadable Minecraft datapack. Lives in `tools/`, not OCaml — packaging is pure file shuffling and a separate script keeps the simulator path (which consumes raw `.mcfunction` files) untouched.

- `tools/pack_datapack.py` — Python 3 packager. Takes `--input <build dir> --name <pack name> --output <dir-or-zip>`, copies every `*.mcfunction` under `--input` into `data/mcaml/function/`, keeping subfolders (a nested build's `fib/call1.mcfunction` becomes `mcaml:fib/call1`), and synthesizes `pack.mcmeta` (data formats 48-121, i.e. 1.21 through 26.3, in both the old `pack_format`/`supported_formats` and the 1.21.9+ `min_format`/`max_format` styles), `data/mcaml/function/init.mcfunction` (registers the `vars` objective, zeroes `mcaml:stk frames` / `mcaml:tmp args`, raises the command-chain game rule: `max_command_sequence_length` in the base pack, `maxCommandChainLength` via the `mcaml_legacy_gamerules/` overlay for formats <= 93, since 1.21.11 renamed it and one unparsable line makes vanilla drop the whole file), and `data/minecraft/tags/function/load.json` (wires `mcaml:init` to `#minecraft:load`). Refuses to overwrite a user-provided top-level `init.mcfunction`. Zip mode uses sorted entries + a fixed epoch so rebuilds are byte-identical.
- `tools/README.md` — entrypoint convention for chat-driven invocation: set `param_N` in the `vars` objective, run `/function mcaml:<name>`, read `$ret` from `vars`. Worked example: `test_full_chain.mcaml` returns `$ret = 70`.
- `tools/MANUAL_TEST.md` — five-minute checklist for verifying a packed datapack against `sim.py` in real Minecraft. Used as the correctness gate whenever a change touches codegen, the runtime conventions, or the packager.
- `main.ml` reserves the top-level function name `init` (errors before alpha-renaming) so user programs can't clobber the synthesized loader. Same treatment is the right move for any future synthesized name.
