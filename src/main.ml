open Ast

(* When MCAML_DUMP_CFG=1, dump each function's post-regalloc CFG + emitted
   commands to stderr after Phase 3. *)
let dump_cfg = try Sys.getenv "MCAML_DUMP_CFG" = "1" with Not_found -> false

(* When MCAML_DUMP_LOOPS=1, run dominator + loop detection over each
   non-template cfg_func and dump the results to stderr. Read-only —
   does not mutate the CFG. Used by the M4 §10 stage 1 verification. *)
let dump_loops = try Sys.getenv "MCAML_DUMP_LOOPS" = "1" with Not_found -> false

(* When MCAML_DUMP_IV=1, run basic induction-variable detection over
   each non-template cfg_func and dump the result to stderr. Read-only;
   part of the SR §1 stage-1 verification. *)
let dump_iv = try Sys.getenv "MCAML_DUMP_IV" = "1" with Not_found -> false

(* When MCAML_DUMP_COSTS=1, after each cfg_func is lowered to files,
   dump the static [Cost.estimate_func] estimate alongside the actual
   command counts of every emitted .mcfunction file. Used to spot-check
   the §1.2 cost model against reality. *)
let dump_costs = try Sys.getenv "MCAML_DUMP_COSTS" = "1" with Not_found -> false

(* When MCAML_NO_TICK_SPLIT=1, skip the §1.4 straight-line splitter so a
   single .mcfunction file can exceed [MCAML_TICK_BUDGET]. Used for A/B
   measurement and for debugging generated output without the
   __cont<N> fan-out obscuring line counts. *)
let no_tick_split = try Sys.getenv "MCAML_NO_TICK_SPLIT" = "1" with Not_found -> false

(* Output directory for emitted .mcfunction files.
     - `-o <dir>` CLI flag takes precedence
     - else MCAML_OUT env var
     - else current working directory (backwards compat for test harness)
   If the chosen directory doesn't exist, we create it (non-recursively).
   The optional positional input file (`./mcaml prog.mcaml -o build`) is
   [cli.input]; without one the program is read from stdin. All options
   are parsed once, by [Cli.parse]. *)
let out_dir_of (cli : Cli.t) : string =
  match cli.Cli.out_dir with
  | Some d -> d
  | None ->
      (try Sys.getenv "MCAML_OUT" with Not_found -> ".")

let ensure_dir (d : string) : unit =
  if d = "." || d = "" then ()
  else if Sys.file_exists d then
    (if not (Sys.is_directory d) then
       failwith (Printf.sprintf "mcaml: -o %s: not a directory" d))
  else
    (* mkdir -p handles nested paths and is-already-there races. *)
    let rc = Sys.command (Printf.sprintf "mkdir -p %s" (Filename.quote d)) in
    if rc <> 0 then
      failwith (Printf.sprintf "mcaml: cannot create output dir %s" d)

(* M3c-1a: two-phase pipeline.

   Phase 1: parse + for each Fun do alpha -> type -> knormal -> tco ->
            cfg_build. Store the resulting cfg_func in a hashtable keyed
            by function name, preserving source order in a parallel list
            so emission is deterministic.

   Phase 2: Inline.run on the full function table (M3c-1b). A no-op
            placeholder for M3c-1a; wired in once inline.ml lands.

   Phase 3: for each function in source order, run
            Optimize -> Regalloc -> Codegen_cfg, then write files. *)

(* ---- diagnostics: one error per def, every def (PRODUCTION_PLAN 1d) ---- *)

(* The message an error is reported with, without its location prefix;
   [None] for exceptions that are not diagnostics (compiler crashes). *)
let describe_error = function
  | Typing.Error m -> Some ("Type Error: " ^ m)
  | Failure m -> Some m
  | _ -> None

(* "<file>:<line>:<col>: " when the error has a recorded location. *)
let at = function
  | Some l -> Srcloc.to_string l ^ ": "
  | None -> ""

(* [per_def_errors phase defs]: run [phase] on every def instead of
   stopping at the first error, and keep ONE error per user function: the
   earliest by source position among the def and the helpers lifted out
   of it (a __for/__lam helper's error, found by provenance —
   Srcloc.user_fun — competes with its parent's, since one usually causes
   the other). Each error's location is captured as soon as it is caught
   — Srcloc remembers only the latest exception's. Once an error has
   been recorded, any other exception from a later def is taken as a
   follow-on of it and dropped, so the real errors still get printed. If
   anything failed, print every kept error in source order (located ones
   first, then the rest in def order) and exit 2 before any file is
   written; otherwise return the results. *)
let per_def_errors (phase : def -> 'a) (defs : def list) : 'a list =
  (* owner -> (loc, message); [order] keeps first-failure order. *)
  let kept : (string, Srcloc.t option * string) Hashtbl.t = Hashtbl.create 8 in
  let order = ref [] in
  let anon = ref 0 in
  let earlier a b = match a, b with
    | Some a, Some b -> Srcloc.compare a b < 0
    | Some _, None -> true
    | _ -> false
  in
  let results =
    List.filter_map (fun d ->
      let owner = match d with
        | Fun (n, _, _, _) | Val (n, _) -> Srcloc.user_fun n
        | _ -> incr anon; Printf.sprintf " def%d" !anon
      in
      match phase d with
      | r -> Some r
      | exception e ->
          let loc = Srcloc.loc_of_exn e in
          (match describe_error e with
           | None when !order = [] -> raise e
           | None -> ()
           | Some m ->
               (match Hashtbl.find_opt kept owner with
                | None ->
                    Hashtbl.add kept owner (loc, m);
                    order := owner :: !order
                | Some (l0, _) when earlier loc l0 ->
                    Hashtbl.replace kept owner (loc, m)
                | Some _ -> ()));
          None
    ) defs
  in
  if !order = [] then results
  else begin
    let errs = List.rev_map (Hashtbl.find kept) !order in
    let located =
      List.stable_sort (fun (a, _) (b, _) ->
        match a, b with
        | Some a, Some b -> Srcloc.compare a b
        | _ -> 0)
        (List.filter (fun (l, _) -> l <> None) errs)
    in
    let unlocated = List.filter (fun (l, _) -> l = None) errs in
    List.iter (fun (l, m) -> Printf.eprintf "%s%s\n" (at l) m)
      (located @ unlocated);
    exit 2
  end

(* ---- frontend: per-def preparation before Phase 1 ---- *)

(* Reserve names the datapack packager synthesizes (tools/pack_datapack.py).
   `init.mcfunction` is minted at packaging time and wired to
   #minecraft:load; a user-defined `init` would silently clobber it. *)
let check_reserved_names program =
  List.iter (function
    | Fun ("init" as n, _, _, _) ->
        Srcloc.at_name n @@ fun () ->
        failwith "mcaml: function name 'init' is reserved by the datapack packager"
    | _ -> ()
  ) program

(* Phase D: register type declarations in source order BEFORE
   for_lift runs — for_lift's walk consults Typing.infer for Let
   RHS types, which needs the ctor environment populated. Source
   order means a type must be declared before first use (no
   forward references between type declarations in v1). *)
let register_type_decls = Typing.register_types

(* Phase G: top-level `val`s — see global_vals.ml (shared with the
   language server). *)
let collect_globals = Global_vals.collect

(* Phase 1a (E4): type every Fun — check bodies against declared/omitted
   return types and generalize signatures. *)
let type_user_funs =
  Typing_program.run
    ~each:(fun f ds -> ignore (per_def_errors f ds))
    ~refs:For_lift.ref_captures_of ~is_loop:For_lift.is_synthetic_name

(* For debuginfo.json: which variables hold a string or a char. *)
let text_type program =
  let types = Hashtbl.copy Typing_core.bind_types in
  List.iter (function
    | Ast.Fun (_, params, _, _) ->
        List.iter (fun (x, t) -> Hashtbl.replace types x t) params
    | _ -> ()) program;
  let text = function
    | Ast.TString -> Some "string" | Ast.TChar -> Some "char" | _ -> None in
  let find x = Option.map Typing_unify.resolve (Hashtbl.find_opt types x) in
  fun x ->
    match String.split_on_char ' ' x with
    | [ "ref"; r ] ->
        (match find r with
         | Some (Ast.TRef t) -> text (Typing_unify.resolve t)
         | _ -> None)
    | _ -> Option.bind (find x) text

(* Phase 1b (E6): zonk every def — residual tvars are bound to TInt
   (§13.10 decision 5) — so knormal and everything below see fully
   resolved, concrete typs. All typing (including for_lift's oracle)
   is complete by this point, so the destructive default cannot
   constrain anything retroactively. *)
let zonk_program program =
  List.map (function
    | Fun (name, params, ret, body) ->
        Fun (name,
             List.map (fun (n, t) -> (n, Typing.zonk_default t)) params,
             Typing.zonk_default ret, Erase.expr body)
    | d -> d) program

(* ---- Phase 1c: lower every Fun to a cfg_func ---- *)

let build_fn_table program
  : (string, Cfg.cfg_func) Hashtbl.t * string list =
  (* Pre-seed ref slots for the WHOLE program before any def is
     normalized: for_lift emits an inner loop's helper before the outer
     helper whose body binds the ref, so knormal's normalize-time
     registration alone misses refs read from a nested lifted loop. *)
  Knormal.seed_ref_env program;
  let fn_table : (string, Cfg.cfg_func) Hashtbl.t = Hashtbl.create 16 in
  let fn_order : string list ref = ref [] in
  ignore (per_def_errors (fun def ->
    match def with
    | Val _ | Do _ | TypeDecl _ | RecordDecl _ | TypeAlias _ | TypeRec _ -> ()
    | Fun (name, _, _, _) ->
        (match Codegen.compile_def_to_cfg def with
         | None -> ()
         | Some cfg ->
             Hashtbl.replace fn_table name cfg;
             fn_order := name :: !fn_order)
  ) program);
  (fn_table, List.rev !fn_order)

(* ---- Phase 2: whole-program passes over the function table ---- *)

let run_whole_program_passes fn_table =
  (* Phase 2a: leaf inliner. Disable with MCAML_NO_INLINE=1 (or the
     MCAML_O0=1 umbrella) for A/B measurement. *)
  let no_inline = Cfg.pass_disabled "MCAML_NO_INLINE" in
  if not no_inline then Inline.run fn_table;

  (* Phase F3+F4: closure escape analysis + specialization. Sits
     between Inline.run and Monomorphize.run per §13.12 decision 3 —
     needs the same post-inline whole-program visibility the inliner
     itself needs. Mutates fn_table in place (may add clones); any
     new entries are picked up by the same extra_names diff in
     [extend_fn_order] that already generically covers Monomorphize's
     own clones, so no separate fn_order plumbing is needed here. *)
  let no_closure_spec = Cfg.pass_disabled "MCAML_NO_CLOSURE_SPEC" in
  if not no_closure_spec then Closure_spec.run fn_table;

  (* Phase 2b: monomorphize array-parameterized templates. After this
     the table still contains the templates but they're marked
     is_template=true and skipped during emit. *)
  Monomorphize.run fn_table;

  (* Phase F5: whole-program closure-shape table. Computed right after
     Closure_spec.run per §13.12 decision 5's own framing ("after F3's
     whole-program escape analysis has enumerated every Escaping
     closure shape") — every IClosureMake still in fn_table at this
     point is either genuinely Escaping or budget-exceeded; Known
     instances were already rewritten away above. Empty (zero codes)
     on any program with no closures at all — every downstream
     consumer treats that as a no-op, so canary programs are
     unaffected.

     MUST run AFTER Monomorphize.run, not before (this used to run
     before, on the stated belief that "monomorphize never touches
     TFun/closure machinery" made the ordering immaterial — that
     belief was wrong and caused a real bug: [Closure_layout.compute]
     skips [is_template] functions when scanning for [IClosureMake],
     but [is_template] is set purely from a function's OWN params
     having an array/matrix type, independent of whether a closure is
     lexically constructed inside its body. A function that merely
     takes an array parameter AND happens to also build an unrelated
     closure (one that captures no array at all) was a template at
     the old pre-Monomorphize call site, so its [IClosureMake] was
     invisible to the shape table — then Monomorphize cloned it into
     concrete, non-template copies whose inherited [IClosureMake] was
     never registered, and codegen_cfg's [Closure_layout.code_of]
     crashed with "has no assigned code" on every such clone. Running
     this after Monomorphize means every surviving non-template
     function (originals AND clones) gets scanned, so no
     array-parameterized function can hide a closure from this table
     again. Still safely before Phase 3 (regalloc/codegen/DCE), so
     the existing "deliberately NOT computed post-DCE" reasoning
     below is unaffected by this move — that concern is entirely
     about Optimize.run's placement, a different pass. *)
  let closure_layout = Closure_layout.compute fn_table in
  Cost.apply_overhead := Closure_layout.max_overhead closure_layout;

  (* Deliberately NOT computed post-DCE (a tempting-looking refinement
     that would let a program whose lambdas are all Known emit zero
     apply/apply_dispatch_<N> files instead of a few harmless dead
     ones): DCE only happens per-function inside Optimize.run, which
     main.ml's Phase 3 loop runs interleaved with regalloc/codegen one
     function at a time via Codegen.compile_cfg_to_files. Pulling
     Optimize.run out into a separate whole-table pre-pass (so this
     table could be computed from a post-DCE snapshot) was tried and
     reverted — it changed unroll.ml's cross-function caller-constant
     resolution timing enough to make scripts/tests/test_arr_set.mcaml (one
     of the five canaries) unroll differently, a real behavior change
     for a program that doesn't even use closures. Per §13's own
     escalation trigger ("an existing test changes its output or
     command count"), that risk isn't worth taking for a purely
     cosmetic win. The accepted cost: a handful of dead
     (unreachable-but-emitted) apply_dispatch_<N> files can appear for
     an all-Known-lambda program — harmless, since the actual compiled
     function bodies still contain zero apply-dispatch references
     either way (F3+F4's zero-cost claim is about what a Known
     closure's OWN call sites compile to, not about whether some other,
     unrelated Escaping shape elsewhere in the same program leaves a
     same-named dead file behind). *)
  closure_layout

(* Extend fn_order with any clones that monomorphize added. *)
let extend_fn_order fn_table fn_order =
  let extra_names =
    Hashtbl.fold (fun k _ acc ->
      if List.mem k fn_order then acc else k :: acc) fn_table []
  in
  fn_order @ List.rev extra_names

(* ---- read-only dump hooks ---- *)

(* M4 §10 stage 1: optional read-only dump of dominators + loops
   per non-template cfg, before any Phase 3 mutation. *)
let run_dump_hooks fn_table fn_order =
  if dump_loops then
    List.iter (fun name ->
      let cfg = Hashtbl.find fn_table name in
      if cfg.Cfg.is_template then () else begin
        let idom = Dominators.compute cfg in
        let loops = Loop_detect.find_loops cfg idom in
        Printf.eprintf "=== loops in %s ===\n" name;
        Printf.eprintf "%s" (Dominators.dump cfg idom);
        Printf.eprintf "%s%!" (Loop_detect.dump_loops loops)
      end
    ) fn_order;

  if dump_iv then
    List.iter (fun name ->
      let cfg = Hashtbl.find fn_table name in
      if cfg.Cfg.is_template then () else begin
        let table = Strength_reduce.analyze cfg in
        Printf.eprintf "%s%!" (Strength_reduce.dump cfg table)
      end
    ) fn_order

(* ---- Phase A: entry-point + dynamic-heap analysis ---- *)

(* KNOWN, CONFIRMED, UNFIXED HAZARD (documented rather than rejected
   — see below for why a compiler-enforced check isn't safe to ship):
   a public entry P that makes an ordinary (non-tail) ICall — directly
   or transitively through other helper functions — into a function
   G with a self-tail loop is unsafe the moment G's loop actually
   needs to yield mid-run. Minecraft's `function` command returns
   control to the IMMEDIATE caller the instant the callee finishes
   OR executes an explicit `return`, and tick_guard's per-iteration
   budget guard does exactly that (`schedule ... 1t; return 0`) on
   every yield — NOT "the whole call chain unwinds," just one level.
   So P resumes immediately after its `function mcaml:G` line,
   reaches its own §4.4 end-of-invocation reset (appended
   unconditionally after P's last command, since P — not G, which
   `called_by_other` correctly marks non-public — is the one
   [is_public_entry] fires for), and wipes
   `mcaml:objpool` while G's scheduled continuation is still
   mid-flight and depends on that exact state next tick. Confirmed
   by direct repro (2026-07-08): a wrapper plain-calling a self-tail
   array loop under a low MCAML_LOOP_ITER_LIMIT gets its heap wiped
   after the loop's FIRST partial run, then crashes resuming the
   scheduled continuation next tick.

   This is the exact hazard scripts/tests/stress_test.mcaml's S8 comment
   documents finding and works around by making the self-tail loop
   itself the sole public entry (folding any one-time setup into an
   `i = 1` guard inside the loop) rather than introducing a
   wrapper — but that was only ever a per-test workaround, never a
   compiler guarantee.

   A compile-time rejection of "any public entry that can reach a
   self-tail function via ICall" was tried and reverted: EVERY
   self-tail loop gets tick_guard's yield machinery woven in
   unconditionally, regardless of whether it will ever actually
   iterate past the budget for realistic inputs (e.g.
   mc_test_suite.mcaml's `sum_list`, called from `run_all`, over
   lists far shorter than the default 1024-iteration budget) — so a
   blanket static rejection has no way to distinguish "structurally
   has a self-tail loop" from "will actually span multiple ticks
   for this program's real inputs" (a runtime-data-dependent
   question with no static bound anywhere in this compiler) and
   broke large amounts of legitimate, already-working code the
   moment it was tried.

   A runtime fix (a global "$tick_yielded" flag, set by tick_guard
   right before its yield and checked by the wrapper's reset) was
   also sketched and rejected: it correctly SKIPS the wrapper's
   premature reset on a yield, but then nothing ever fires the
   reset once G's OWN scheduled continuation later truly
   completes — that continuation re-enters via a direct scheduled
   call to G, never back through P, and G itself is not a public
   entry (something else calls it) so it carries no reset of its
   own either. The pool would simply never get reclaimed for that
   invocation rather than being corrupted — better than a crash,
   but still wrong, and building the "G must inherit a reset ITS
   OWN true-completion path fires, once it's known to be
   reachable from a heap-using public entry" plumbing needed to
   close that gap is a real multi-file architecture change, not a
   proportionate scope for a bug-hunting pass.

   Net: no compiler-level fix ships for this in v1. Follow
   stress_test.mcaml's S8 pattern — fold any one-time setup into
   the self-tail function itself (guarded on the first iteration)
   so it is the sole public entry — for any program where the
   self-tail loop might realistically span more than one tick's
   iteration budget. *)

(* Phase A / A9: compute the public-entry set and the any-dyn-heap
   flag before Phase 3 fires. A non-template function is "public"
   iff no other non-template function calls it via ICall. The flag
   gates reset emission so static-only programs stay byte-identical
   against the pre-Phase-A baseline — reset is a no-op when no
   heap op ever fires. Returns (any_dyn_heap_use, is_public_entry). *)
let compute_entry_info fn_table closure_layout
  : bool * bool * (string -> bool) =
  let called_by_other : (string, unit) Hashtbl.t = Hashtbl.create 16 in
  let any_dyn_heap_use = ref false in
  let any_string = ref (Str_op.literals () <> []) in
  let any_closure = ref false in
  Hashtbl.iter (fun _ (cfg : Cfg.cfg_func) ->
    if not cfg.Cfg.is_template then
      Array.iter (fun (b : Cfg.block) ->
        List.iter (fun instr ->
          (match instr with
           | Cfg.ICall (_, f, _) -> Hashtbl.replace called_by_other f ()
           | Cfg.IArrayConst _ | Cfg.IArrayMake _ | Cfg.IArrayGet _
           | Cfg.IArraySet _ | Cfg.IArrayLen _
           (* Phase B: cons ops also consume dynamic memory (the
              objpool), so a cons-only program still needs the
              end-of-invocation arena reset. *)
           | Cfg.ICons _ | Cfg.IHead _ | Cfg.ITail _
           (* Phase D: ADT cells also live in the objpool, so an
              ADT-only program still needs the end-of-invocation
              arena reset. *)
           | Cfg.IAdtAlloc _ | Cfg.ITagGet _ | Cfg.IFieldGet _ ->
               any_dyn_heap_use := true
           | Cfg.IClosureMake _ -> any_closure := true
           | Cfg.IString (_, op) ->
               any_string := true;
               if Str_op.allocates op then any_dyn_heap_use := true;
               (match op with
                | Print ps when Str_op.leaves_open ps -> String_gen.held := true
                | _ -> ())
           | _ -> ())
        ) b.Cfg.instrs
      ) cfg.Cfg.blocks
  ) fn_table;
  let is_public_entry (name : string) : bool =
    match Hashtbl.find_opt fn_table name with
    | Some cfg when not cfg.Cfg.is_template ->
        (* A lambda-lifted helper reachable only via the closure
           apply-dispatch trampoline (F5) is invoked through
           `IApply` -> `mcaml:apply` -> `apply_dispatch_N` ->
           `return run function mcaml:<helper>`, a call edge that
           lives in generated command STRINGS, not in any `ICall`
           the `called_by_other` walk above can see. Without this
           exclusion such a helper is (wrongly) treated as an
           orphan public entry and gets the §4.4 reset epilogue
           appended, wiping mcaml:objpool mid-invocation
           the moment the SAME closure (or any other live heap
           handle) is used again after that call returns. Mirrors
           the existing reasoning for TFun-typed functions never
           being externally invocable (F3+F4): a closure helper is
           a genuine public entry only if nothing in the program
           ever constructs a closure over it. *)
        not (Hashtbl.mem called_by_other name)
        && not (Hashtbl.mem closure_layout.Closure_layout.shapes name)
    | _ -> false
  in
  (* Phase C decision #5. Region save slots [$region_save_<k>_*] are
     global scoreboard, indexed by lexical depth. Two region-containing
     functions on the same call chain would both bump their own k=0,
     clobbering each other's saved bump-counter values — the enclosing
     function's region exit would then truncate back to the callee's
     save mark instead of its own, leaking memory. v1 sidesteps this
     by requiring that any function containing a region block is a
     public entry point: public entries are by definition not reachable
     from another function's body, so save-slot collisions can't arise.
     Lift path: save/restore region save slots across non-leaf calls
     via mcaml:stk frames; not worth it for v1. *)
  Hashtbl.iter (fun name (cfg : Cfg.cfg_func) ->
    if not cfg.Cfg.is_template then begin
      let contains_region =
        Array.exists (fun (b : Cfg.block) ->
          List.exists (fun i ->
            match i with
            | Cfg.IRegionEnter _ | Cfg.IRegionExit _ -> true
            | _ -> false) b.Cfg.instrs) cfg.Cfg.blocks
      in
      Srcloc.at_site ("region in " ^ name) @@ fun () ->
      if contains_region && Srcloc.is_lifted name then
        (* A for-loop body or lambda is compiled to a helper that its
           enclosing function calls — directly, or through the apply
           dispatcher when the closure is not specialized (MCAML_O0,
           escaping closures), which [called_by_other] does not see.
           Either way it is never an entry point; say what the user
           actually wrote. *)
        failwith
          (Printf.sprintf
             "in function '%s': region (fun () -> ...) cannot appear \
              inside a loop body, a lambda or a local function — put \
              the region around the whole loop (or the code using the \
              lambda) instead"
             (Srcloc.user_fun name))
      else if contains_region && Hashtbl.mem called_by_other name then
        failwith
          (Printf.sprintf
             "function '%s' uses region (fun () -> ...) but is called \
              by another function; for now a region may only appear in \
              an entry-point function (one that no other function \
              calls) — move the region into the caller"
             (Srcloc.user_fun name))
    end) fn_table;
  (* A program whose only cells are closures has never had them freed;
     one with strings does. *)
  if !any_string && !any_closure then any_dyn_heap_use := true;
  (!any_dyn_heap_use, !any_string, is_public_entry)

(* What a public entry does last: show text still waiting for its newline
   and empty the heap (DYNMEM_PLAN.md §4.4). With strings, that is a file:
   how many literals stay is known only after all code is generated. *)
let reset_cmds ~any_dyn_heap_use ~any_string =
  if not any_dyn_heap_use then []
  else if any_string then ["function mcaml:" ^ String_rt.reset_file]
  else [
    "data modify storage mcaml:objpool cells set value []";
    "scoreboard players set $objpool_next vars 0";
  ]

let epilogue_cmds ~any_dyn_heap_use ~any_string =
  (if !String_gen.held then String_rt.flush else [])
  @ reset_cmds ~any_dyn_heap_use ~any_string

(* Target: the body file if LICM split fired (else the main file).
   Append must happen before tick_split so reset commands ride into
   the terminal __cont slice naturally. *)
let append_epilogue epilogue (name : string)
    (files : (string * string list) list)
    : (string * string list) list =
  let target = Tick_guard.entry_file_name files name in
  List.map (fun (f, cmds) ->
    if f = target then (f, cmds @ epilogue) else (f, cmds)
  ) files

(* ---- Phase 3: optimize, regalloc, codegen ---- *)

(* Only count reachable blocks: the unroller replaces a
   TTail-terminated body with cloned per-iteration blocks and
   redirects the header to the first iteration, but leaves the
   original body block in place with its TTail terminator intact
   and an empty preds list. Scanning every block would see that
   stale TTail and mark the function as "still a self-loop",
   causing tick_guard to prepend a budget guard to a function that
   has no runtime self-recursion at all. The result: every call to
   the unrolled helper bumps $tick_iters and can yield via
   `schedule ... 1t ; return 0`, corrupting any caller that
   depended on the unrolled body running to completion.
   [Cfg.block_is_reachable] is codegen_cfg's emission gate. *)
(* On a call-graph cycle through a direct call, a tail call to another
   function (a self tail call is a loop: [has_self_tail]) or a closure
   application. An [IApply] may reach every lambda the apply dispatcher
   knows ([closure_layout]), as in Call_windows: an over-approximation
   that at worst gives a non-recursive function a checkpoint. Not
   [Codegen.reaches_back], whose blindness to closures the arm outliner
   relies on. *)
let is_recursive fn_table ~closure_layout name (cfg : Cfg.cfg_func) : bool =
  let lambdas =
    Array.to_list closure_layout.Closure_layout.by_code
    |> List.map (fun s -> s.Closure_layout.fname)
  in
  let seen = Hashtbl.create 16 in
  let calls (b : Cfg.block) =
    List.concat_map (function
      | Cfg.ICall (_, g, _) -> [ g ]
      | Cfg.IApply _ -> lambdas
      | _ -> []) b.Cfg.instrs
  in
  let rec reaches g =
    g = name
    || (not (Hashtbl.mem seen g) && begin
          Hashtbl.add seen g ();
          match Hashtbl.find_opt fn_table g with
          | None -> false
          | Some (c : Cfg.cfg_func) ->
              Array.exists (fun (b : Cfg.block) ->
                List.exists reaches (calls b)
                || (match b.Cfg.term with
                    | Cfg.TTail (h, _) when h = Cfg.apply_target ->
                        List.exists reaches lambdas
                    | Cfg.TTail (h, _) -> reaches h
                    | _ -> false)) c.Cfg.blocks
        end)
  in
  Array.exists (fun (b : Cfg.block) ->
    Cfg.block_is_reachable cfg b
    && (List.exists reaches (calls b)
        || (match b.Cfg.term with
            | Cfg.TTail (g, _) when g = Cfg.apply_target ->
                List.exists reaches lambdas
            | Cfg.TTail (g, _) when g <> name -> reaches g
            | _ -> false))) cfg.Cfg.blocks

(* The scheduler: guarded loops whose trip count is a compile-time
   constant (Unroll.static_trip), for Yield_unwind.checkpoints. *)
let static_trips : (string * int) list ref = ref []

let has_self_tail (cfg : Cfg.cfg_func) : bool =
  Array.exists
    (fun b ->
      Cfg.block_is_reachable cfg b
      && (match b.Cfg.term with
          | Cfg.TTail (f, _) when f = cfg.Cfg.fname -> true
          | _ -> false))
    cfg.Cfg.blocks

(* MCAML_DUMP_COSTS reporting for one function's emitted files. *)
let report_costs name (cfg : Cfg.cfg_func)
    (files : (string * string list) list) : unit =
  let est = Cost.estimate_func cfg in
  let body_name = name ^ "__body" in
  let own_actual =
    List.fold_left (fun acc (fname, cmds) ->
      if fname = name || fname = body_name
      then acc + List.length cmds else acc) 0 files
  in
  let drift =
    if own_actual = 0 then 0.0
    else
      float_of_int (est - own_actual)
      /. float_of_int own_actual *. 100.0
  in
  Printf.eprintf
    "[cost] %s: estimate=%d own_actual=%d drift=%+.1f%%\n"
    name est own_actual drift;
  List.iter (fun (fname, cmds) ->
    let tag =
      if fname = name || fname = body_name then "main "
      else "help " in
    Printf.eprintf "[cost]   %s%s.mcfunction: %d lines\n"
      tag fname (List.length cmds)
  ) files

(* MCAML_DUMP_CFG reporting for one function's post-regalloc CFG. *)
let report_cfg name (cfg : Cfg.cfg_func)
    (files : (string * string list) list) : unit =
  Printf.eprintf "--- CFG dump for %s (post-regalloc) ---\n" name;
  Printf.eprintf "%s" (Cfg.dump_func cfg);
  List.iter (fun (fname, cmds) ->
    Printf.eprintf "=== %s.mcfunction ===\n" fname;
    List.iter (fun c -> Printf.eprintf "  %s\n" c) cmds) files;
  Printf.eprintf "---\n%!"

(* Phase 3: optimize, regalloc, codegen. Accumulate files first so
   Phase 4 (tick-split) can see the full program before anything
   hits disk. Alongside the files, collect the names of every
   function that is its own self-tail-call target — those need a
   tick guard prepended in Phase 5. Returns (all_files, guarded_funs)
   in emission order. *)
(* Optimizer plan P2 (MCAML_NO_INLINE2=1 / MCAML_O0=1 to skip): instead
   of optimizing each function right before its regalloc/codegen, optimize
   the whole table first, run the post-optimize re-inline round
   ([Inline.run_post]: unrolled helpers are small leaves by now, so
   chains like main_test -> dot -> dot__for1 collapse), drop internal
   helpers it left without callers, then finish each function (SROA +
   M3a + scalar LICM). User-written functions and closure targets are
   never dropped. With the flag set the driver is exactly the old
   interleaved optimize/regalloc/codegen loop. *)
let no_inline2 = Cfg.pass_disabled "MCAML_NO_INLINE2"

let pre_optimize ~fn_table ~closure_layout ~fn_order ~user_fns
  : string list =
  if no_inline2 then fn_order
  else begin
    List.iter (fun name ->
      let cfg = Hashtbl.find fn_table name in
      if not cfg.Cfg.is_template then Optimize.run_core ~fn_table cfg)
      fn_order;
    let keep n =
      List.mem n user_fns
      || Hashtbl.mem closure_layout.Closure_layout.shapes n
    in
    let removed =
      Inline.run_post ~m3a:Optimize.m3a_fixedpoint ~keep ~order:fn_order
        fn_table
    in
    let fn_order = List.filter (fun n -> not (List.mem n removed)) fn_order in
    List.iter (fun name ->
      let cfg = Hashtbl.find fn_table name in
      if not cfg.Cfg.is_template then Optimize.finish ~fn_table cfg)
      fn_order;
    fn_order
  end

let emit_functions ~fn_table ~closure_layout ~fn_order
    ~epilogue_cmds ~is_public_entry
  : (string * string list) list * (string * int) list =
  let all_files : (string * string list) list ref = ref [] in
  (* Each entry is (function_name, per_iter_body_cost_in_commands).
     Tick_guard uses the cost to compute a per-loop iteration limit
     so the generated chain stays under MCAML_TICK_COMMANDS per tick. *)
  let guarded_funs : (string * int) list ref = ref [] in
  let epilogue name = epilogue_cmds <> [] && is_public_entry name in
  (* 3b call windows: optimize + regalloc EVERY function first, then lay
     out the slot windows over the whole call graph, then emit. With
     MCAML_NO_CALL_WINDOWS=1 the old per-function interleaving
     (optimize -> regalloc -> codegen, one function at a time) is kept,
     so the output is byte-identical to before. *)
  let windows =
    if Call_windows.disabled () then None
    else begin
      List.iter (fun name ->
        let cfg = Hashtbl.find fn_table name in
        if not cfg.Cfg.is_template then
          Codegen.prepare_cfg ~fn_table ~epilogue:(epilogue name)
            ~optimized:(not no_inline2) cfg)
        fn_order;
      Some (Call_windows.run fn_table closure_layout fn_order)
    end
  in
  List.iter (fun name ->
    let cfg = Hashtbl.find fn_table name in
    if cfg.Cfg.is_template then () else
    let files =
      match windows with
      | None ->
          Codegen.compile_cfg_to_files ~fn_table ~closure_layout
            ~epilogue:(epilogue name)
            ~optimized:(not no_inline2) cfg
      | Some w ->
          Codegen.emit_cfg ~fn_table ~closure_layout
            ~clobbers:w.Call_windows.clobbers cfg
    in
    Layout.register_function_files name files;
    let files =
      if epilogue name then append_epilogue epilogue_cmds name files
      else files
    in
    let files =
      if has_self_tail cfg then begin
        (* Per-iter cost = the body of the loop as lowered to commands,
           i.e. the reachable blocks of the CFG plus their terminator.
           Excludes the LICM preheader (which runs once at entry, not
           per iteration) and the wrapper's dispatch line. Matches
           what Tick_guard's [entry_file_name] targets. *)
        let body_cost =
          Array.fold_left (fun acc b ->
            if Cfg.block_is_reachable cfg b then acc + Cost.estimate_block b
            else acc)
            0 cfg.Cfg.blocks
        in
        guarded_funs := (name, body_cost) :: !guarded_funs;
        if Yield_unwind.enabled () then
          (match Unroll.static_trip fn_table cfg with
           | Some t -> static_trips := (name, t) :: !static_trips
           | None -> ());
        (* Stale-counter fix: append the $tick_iters reset to the tail
           of the guarded entry file so it fires exactly once, on the
           natural-exit frame (iterations leave early via `return run`,
           yields via `return 0`). Appended pre-tick_split, like
           [append_epilogue], so it rides into the terminal __cont slice.
           Skipped when tick_guard itself is disabled — no guard, no
           counter to reset. *)
        if Tick_guard.disabled () || Yield_unwind.enabled () then files
        else begin
          let target = Tick_guard.entry_file_name files name in
          let reset = Tick_guard.reset_cmd ~target_fname:target in
          List.map (fun (f, cmds) ->
            if f = target then (f, cmds @ [reset]) else (f, cmds)) files
        end
      end else if Yield_unwind.enabled () && not (Tick_guard.disabled ())
                  && is_recursive fn_table ~closure_layout name cfg then begin
        (* The scheduler: recursion without a loop (non-tail self
           calls, tree walks, mutual tail calls) gets a checkpoint at its
           entry charging one activation's own cost; otherwise a deep
           recursion runs unbounded in one chain. *)
        (* The CFG estimate is a floor: Yield_unwind prices the
           activation from its emitted files, call helpers included. *)
        let cost =
          Array.fold_left (fun acc b ->
            if Cfg.block_is_reachable cfg b then acc + Cost.estimate_block b
            else acc)
            0 cfg.Cfg.blocks
        in
        guarded_funs := (name, cost) :: !guarded_funs;
        files
      end else files
    in
    if dump_costs then report_costs name cfg files;
    if dump_cfg then report_cfg name cfg files;
    all_files := !all_files @ files
  ) fn_order;
  (!all_files, List.rev !guarded_funs)

(* ---- runtime-file synthesis ---- *)

(* Phase G: synthesize __globals_init.mcfunction with one
   `data modify storage mcaml:heap __g_<name> set value [...]` line
   per global val. Only emitted when the program has at least one
   val, so canary byte-diffs on programs without globals are
   unaffected. *)
let globals_init_files ~main ~strings globals : (string * string list) list =
  if globals = [] && not main && not strings then []
  else
    let cmds =
      List.map (fun (name, _ty, ints) ->
        Codegen_helpers.cmd_arr_lit_const ("__g_" ^ name) ints
      ) globals
    in
    (* The top-level `let () = e`: the file runs at datapack load, once
       the arrays above have their values. *)
    [("__globals_init",
      (if strings then ["function mcaml:" ^ String_rt.init_file] else [])
      @ cmds @ if main then ["return run function mcaml:" ^ Desugar.main_name]
             else [])]

(* Phase F5: shared apply-dispatch runtime. Emitted once per program
   (not per function) iff at least one closure shape survived
   Closure_spec.run — programs with no closures get zero new files,
   so canary byte-diffs are unaffected. [apply.mcfunction] is the
   whole-program $code dispatch chain (§13.12 decision 2: one shared
   function, not one per call-site shape); each
   [apply_dispatch_<code>.mcfunction] is that shape's env-unpack
   trampoline (decision 3). *)
let apply_dispatch_files ?(live : (string -> bool) option) closure_layout
  : (string * string list) list =
  if Array.length closure_layout.Closure_layout.by_code = 0 then []
  else begin
    let shapes = Array.to_list closure_layout.Closure_layout.by_code in
    (* 4a: with an entry set, dispatch only to reachable lambdas. *)
    let shapes =
      match live with
      | None -> shapes
      | Some is_live ->
          List.filter (fun s -> is_live s.Closure_layout.fname) shapes
    in
    let codes = List.map (fun s -> s.Closure_layout.code) shapes in
    let trampolines =
      List.map (fun s ->
        (Printf.sprintf "apply_dispatch_%d" s.Closure_layout.code,
         Codegen_helpers.apply_dispatch_trampoline_body
           s.Closure_layout.n_captured s.Closure_layout.n_args
           s.Closure_layout.fname))
        shapes
    in
    Codegen_helpers.apply_dispatch_files codes @ trampolines
  end

(* ---- Phase 4/5 post-passes + write ---- *)

(* Phase 4: tick-split straight-line overflows into __cont<N> chains
   (plan §1.4). Helper files (_call<N>, _get) are preserved
   unchanged — see tick_split.ml for the safety argument.

   Phase 5: tick-guard insertion (plan §1.6). Prepends a per-iteration
   tick budget guard to the entry file of every TCO'd self-recursive
   function. Runs after the splitter so the guard's commands don't get
   counted against the straight-line budget. *)
let split_and_guard all_files guarded_funs
  : (string * string list) list =
  let split_files =
    if no_tick_split then all_files
    else Tick_split.run all_files
  in
  if Yield_unwind.enabled ()
  then Yield_unwind.checkpoints ~static_trips:!static_trips
      ~guarded:guarded_funs split_files
  else Tick_guard.run ~guarded:guarded_funs split_files

(* Phase A: dedupe by filename (keep first occurrence). Shared dyn-heap
   macro helpers (array_cell_get, cons_head, …) are appended by every
   codegen_cfg.emit call that uses them, so a program with N functions
   touching the dyn heap would otherwise produce N byte-identical
   copies. Existing helper files (_call<N>, <aid>_get) already have
   function-unique names so this is a no-op on the static path. *)
let dedupe_files final_files : (string * string list) list =
  let seen : (string, unit) Hashtbl.t = Hashtbl.create 32 in
  List.filter (fun (fname, _) ->
    if Hashtbl.mem seen fname then false
    else (Hashtbl.add seen fname (); true)
  ) final_files

let write_files out_dir final_files : unit =
  List.iter (fun (fname, cmds) ->
    let filename = Filename.concat out_dir (fname ^ ".mcfunction") in
    (* MCAML_NESTED_FILES: [fname] may be a path like [fib/call1]. *)
    ensure_dir (Filename.dirname filename);
    let oc = open_out filename in
    List.iter (fun c -> Printf.fprintf oc "%s\n" c) cmds;
    close_out oc;
    Printf.printf "Generated %s\n" filename
  ) final_files

(* ---- 4a: entry set ---- *)

(* The entry set: `pub let` names, then MCAML_ENTRIES / -e names.
   Empty means no dead-function elimination (every function is an
   entry, as before). Each name must be a user-written, directly
   invocable function.

   `pub` counts only in the top-level text ([top_file]: the input file,
   or <stdin>), never in an `include`d file: a library marking its own
   API `pub` must not silently turn on pruning — and drop every
   function of the program that includes it. An ignored `pub` gets a
   note on stderr. *)
let resolve_entries ~user_funs ~top_file ~requested fn_table : string list =
  let pubs =
    List.rev !Ast.pub_funs
    |> List.filter_map (fun (n, (l : Srcloc.t)) ->
         if l.Srcloc.file = top_file then Some n
         else begin
           Printf.eprintf
             "%s: note: `pub` ignored in an included file (only the \
              top-level file declares entry points)\n%!"
             (Srcloc.to_string l);
           None
         end)
  in
  let requested = pubs @ requested in
  let requested =
    List.fold_left (fun acc n -> if List.mem n acc then acc else acc @ [n])
      [] requested
  in
  List.iter (fun n ->
    if not (List.mem n user_funs) then
      failwith (Printf.sprintf "mcaml: unknown entry function '%s'" n);
    match Hashtbl.find_opt fn_table n with
    | Some cfg when not cfg.Cfg.is_template -> ()
    | _ ->
        failwith
          (Printf.sprintf
             "mcaml: entry function '%s' is not directly invocable: its \
              array/matrix or function-typed parameters are specialized \
              at each call site, so it has no standalone file" n)
  ) requested;
  requested

(* ---- driver ---- *)

let () =
  let cli, env_entries, warn =
    try
      let cli = Cli.parse (List.tl (Array.to_list Sys.argv)) in
      (match cli.Cli.chain_limit with
       | Some n -> Cost.chain_limit := n
       | None -> Option.iter (( := ) Cost.chain_limit) (Cli.env_chain_limit ()));
      let warn =
        Option.fold ~none:Warn.default_config
          ~some:(Warn.configure "MCAML_WARN" Warn.default_config)
          (Sys.getenv_opt "MCAML_WARN") in
      let warn =
        List.fold_left (Warn.configure "-w") warn cli.Cli.warnings in
      (cli, Cli.env_entries (), warn)
    with Failure m -> Printf.eprintf "%s\n" m; exit 2
  in
  let out_dir = out_dir_of cli in
  let input_file = cli.Cli.input in
  let top_file = Option.value input_file ~default:"<stdin>" in
  ensure_dir out_dir;
  let lexbuf_ref = ref (Lexing.from_string "") in
  let lex_loc () = Some (Srcloc.of_lexpos (!lexbuf_ref).Lexing.lex_start_p) in
  try
    (* Pre-lex include splicing (`include "path"` lines). Inside the
       try so a missing include file exits 2 via the Failure arm like
       every other rejection. Relative paths resolve against the cwd
       for the stdin program itself, then against each including
       file's own directory below. *)
    let source, line_map =
      match input_file with
      | None ->
          Source_include.expand_with_map (In_channel.input_all stdin)
      | Some f ->
          let text =
            try In_channel.with_open_bin f In_channel.input_all
            with Sys_error _ ->
              failwith (Printf.sprintf "mcaml: cannot open %s" f)
          in
          Source_include.expand_with_map ~dir:(Filename.dirname f) ~file:f
            text
    in
    Srcloc.set_line_map line_map;
    lexbuf_ref := Lexing.from_string source;
    let lexbuf = !lexbuf_ref in
    let program = Parser.prog Token_locs.read lexbuf in
    (* MCAML_NO_LOCS=1: drop every Ast.Loc right after parsing. Locations
       are diagnostics-only, so this must not change a single emitted
       byte; verify_canary.py compiles each suite both ways and fails
       on any hash difference — catching a pass whose shape match
       forgot to see through a Loc wrapper. *)
    let program =
      if Sys.getenv_opt "MCAML_NO_LOCS" = Some "1"
      then (Srcloc.forget_names ~keep:Builtins.is_dotted; List.map Ast.strip_locs_def program)
      else program
    in
    check_reserved_names program;
    let parsed = program in
    (* Surface forms -> core; may add compiler-supplied functions. *)
    let program = Desugar.run ~each:per_def_errors program in
    let user_funs =
      List.filter_map (function Fun (n, _, _, _) -> Some n | _ -> None)
        parsed
    in
    Layout.set_user_functions
      (List.filter_map (function Fun (n, _, _, _) -> Some n | _ -> None)
         program);
    (* A top-level `let () = e` is an entry point of its own, with or
       without an entry set. *)
    let has_main =
      List.exists (function Fun (n, _, _, _) -> n = Desugar.main_name
                          | _ -> false) program in
    if has_main && List.mem Desugar.main_name user_funs then
      failwith (Printf.sprintf
        "the name '%s' is reserved for the top-level `let () = ..`"
        Desugar.main_name);
    let user_fns =
      if has_main then Desugar.main_name :: user_funs else user_funs in

    (* Alpha-rename once up front so for_lift sees globally-unique binders. *)
    let program = per_def_errors (Alpha.h Alpha.M.empty) program in
    register_type_decls program;

    (* Register fully-annotated fun signatures so for_lift's
       Let-threading oracle (Typing.infer) resolves App return types
       instead of falling back to TInt — required for a lambda that
       CAPTURES a factory-returned closure to get a correctly-typed
       capture param. build_sigs below clears and rebuilds the table
       from the post-for_lift program. *)
    Typing.register_ground_sigs program;

    (* Register global val types before for_lift too: its Let-threading
       oracle (Typing.infer) falls back to TInt on any error, so a
       `let r = ref g.(0)` / `let a = [| g.(0) |]` whose RHS reads a global
       was threaded as TInt and the loop helper got an int capture param
       for a ref/array (a spurious "arg type mismatch" type error). *)
    let globals = collect_globals program in

    (* Desugar explicit partial application (`let g = add(1)`) into
       let-temps + a lambda BEFORE for_lift, which closure-converts
       the synthesized Lambda like any user-written one. *)
    let program = Partial_app.run program in

    (* Hoist every `for` loop into its own top-level tail-recursive helper. *)
    let program = For_lift.run program in

    (* Build the global function-signature table for typing's App rule. *)
    Typing.build_sigs program;

    type_user_funs program;
    Region_check.check program;
    let program = zonk_program program in

    let fn_table, fn_order = build_fn_table program in
    let closure_layout = run_whole_program_passes fn_table in
    let fn_order = extend_fn_order fn_table fn_order in
    run_dump_hooks fn_table fn_order;

    (* 4a: entry set -> reachable functions (None = keep everything). *)
    let entries =
      resolve_entries ~user_funs
        ~top_file
        ~requested:(env_entries @ cli.Cli.entries) fn_table
    in
    Warn.(report warn ~top_file
            (check_names parsed @ check_definitions ~entries parsed));
    let live =
      if entries = [] then None
      else Some (Dfe.reachable_functions fn_table
                   (if has_main then entries @ [Desugar.main_name] else entries))
    in

    (* Dead-val elimination (TODO.md): post-inline/monomorphize (so
       clones' concrete aids are visible), pre-Phase 3. Drops
       unreferenced vals from __globals_init and static-only vals'
       over-emitted `__g_<name>_get` macro files. MCAML_NO_DEADVAL=1
       (or the MCAML_O0 umbrella) keeps every val, e.g. for manual
       in-game LUT inspection. *)
    let no_deadval = Cfg.pass_disabled "MCAML_NO_DEADVAL" in
    let globals, dead_get_filter =
      if no_deadval then globals, (fun files -> files)
      else begin
        (* With an entry set, only the survivors' references count. *)
        let table =
          match live with
          | None -> fn_table
          | Some l -> Dfe.restrict fn_table l
        in
        let referenced, dyn_read = Deadval.collect_refs table in
        (Deadval.filter_globals referenced globals,
         Deadval.drop_dead_get_files dyn_read)
      end
    in

    let any_dyn_heap_use, any_string, is_public_entry =
      compute_entry_info fn_table closure_layout in
    let fn_order =
      pre_optimize ~fn_table ~closure_layout ~fn_order ~user_fns in
    let all_files, guarded_funs =
      emit_functions ~fn_table ~closure_layout ~fn_order
        ~epilogue_cmds:(epilogue_cmds ~any_dyn_heap_use ~any_string)
        ~is_public_entry
    in
    let all_files = dead_get_filter all_files in

    (* F6a: per-lambda specialize/escape report, once every function has
       been through Phase 3 (so [Closure_spec.check_hot_loop]'s hot-loop
       annotations, filled in per-function above, are complete). Always
       on; a lambda-free program never populates the report table, so
       this prints nothing. *)
    let is_live = Option.map (fun l f -> Hashtbl.mem l f) live in
    Closure_spec.print_report
      ~extra:(Closure_layout.extra_per_call ?live:is_live closure_layout);

    let globals_files =
      globals_init_files ~main:has_main ~strings:any_string globals in
    let dispatch_files =
      apply_dispatch_files
        ?live:is_live
        closure_layout
    in
    Layout.register_root globals_files;
    Layout.register_shared dispatch_files;
    let all_files = all_files @ globals_files @ dispatch_files in
    let all_files =
      let run = Hashtbl.create 16 in
      List.iter (fun (_, c) ->
        List.iter (fun l ->
          List.iter (fun (x, _) ->
            if Assertion.is_file x then Hashtbl.replace run x ())
            (Cost.refs l)) c) all_files;
      if Hashtbl.length run = 0 then all_files
      else begin
        let files =
          Assertion.files ~heap:(reset_cmds ~any_dyn_heap_use ~any_string)
            ~held:!String_gen.held ~used:(Hashtbl.mem run) in
        Layout.register_shared files;
        all_files @ files
      end
    in
    (* Last: only now is it known which literals and helpers there are. *)
    let all_files =
      if not any_string then all_files
      else begin
        let literals = Str_op.literals () in
        let reset = String_rt.reset_pool (List.length literals) in
        let budget =
          if Yield_unwind.enabled () && not (Tick_guard.disabled ())
          then Some "$budget" else None in
        let files =
          (String_rt.init_file, String_rt.init literals @ reset)
          :: (String_rt.reset_file, reset)
          :: String_rt.files ~budget in
        Layout.register_shared files;
        all_files @ files
      end
    in
    (* MCAML_REWRITES: before the scheduling passes, which must see them. *)
    let all_files =
      match Rewrites.from_env () with
      | [] -> all_files
      | rs ->
          (* A static trip count describes the original loop file. *)
          static_trips := List.filter (fun (f, _) ->
            not (List.mem_assoc f rs || List.mem_assoc (f ^ "__body") rs))
            !static_trips;
          Rewrites.apply rs all_files
    in

    let final_files = split_and_guard all_files guarded_funs in
    let final_files = dedupe_files final_files in
    (* 4a: drop every file the entries (and __globals_init) cannot
       reach through `function mcaml:` references. *)
    let final_files =
      match live with
      | None -> final_files
      | Some l ->
          let kept =
            Dfe.sweep_files ~roots:(entries @ ["__globals_init"]) final_files
          in
          Dfe.check_consistent ~owner:Layout.owner
            ~user_refs:(Dfe.user_cmd_refs fn_table) l kept;
          kept
    in
    (* 4a: a live function can still end up with no file of its own:
       P2's post-optimize inliner may splice it into every caller, and
       the file sweep then drops it. debuginfo.json lists exactly the
       functions whose file survived. *)
    let debuginfo_keep =
      Option.map (fun _ ->
        let names = Hashtbl.create 64 in
        List.iter (fun (f, _) -> Hashtbl.replace names f ()) final_files;
        fun f -> Hashtbl.mem names f) live
    in
    (* The scheduler: unwind-and-resume yields. After the 4a
       sweep: [F__k<j>] continuations are named only in `{k:"…"}`
       resume records, which the sweep's reference scan cannot see. *)
    let final_files =
      if not (Yield_unwind.enabled ()) then final_files
      else begin
        let public_targets =
          List.filter_map (fun n ->
            if is_public_entry n && List.mem_assoc n final_files
            then Some (Tick_guard.entry_file_name final_files n) else None)
            fn_order
        in
        let public_entries =
          List.filter (fun n -> is_public_entry n && List.mem_assoc n final_files)
            fn_order
        in
        let fs = Yield_unwind.rewrite ~public_targets ~public_entries final_files in
        Layout.register_shared
          (List.filter (fun (n, _) -> List.mem n Yield_unwind.runtime_names) fs);
        if Warn.(enabled warn Lost_executor) then
          Warn.(report warn ~top_file (check_executor fs));
        fs
      end
    in
    let final_files =
      if Srcloc.debug_info then
        List.map (fun (f, cmds) -> (f, Debuginfo.tidy_markers cmds)) final_files
      else final_files
    in
    (* MCAML_NESTED_FILES=1: per-function folders (identity otherwise). *)
    let final_files =
      List.map (fun (f, cmds) -> (f, Codegen_helpers.lower_apply_jump cmds))
        (Layout.finalize final_files) in
    write_files out_dir final_files;
    (* MCAML_DEBUG_INFO: variable map sidecar (no "Generated" line, so
       stdout matches a default build). *)
    if Srcloc.debug_info then
      Debuginfo.write ?keep:debuginfo_keep ~text_type:(text_type program) out_dir
  with
  | Lexer.SyntaxError m ->
      Printf.eprintf "%sLexer: %s\n" (at (lex_loc ())) m; exit 2
  | Typing.Error m as e ->
      Printf.eprintf "%sType Error: %s\n" (at (Srcloc.loc_of_exn e)) m; exit 2
  | Parser.Error ->
      let tok = Lexing.lexeme !lexbuf_ref in
      if tok = "" then
        Printf.eprintf "%sParser Error: unexpected end of input\n"
          (at (lex_loc ()))
      else
        Printf.eprintf "%sParser Error: unexpected '%s'\n"
          (at (lex_loc ())) tok;
      exit 2
  (* Pipeline errors past typing (reserved names, unsupported shapes,
     codegen invariant violations) are raised with [failwith]: user-
     reachable ones in plain language about the program, compiler bugs
     prefixed "internal error:" (PRODUCTION_PLAN 1c). Without
     this arm they still exit nonzero (OCaml's uncaught-exception exit
     is 2) but print a "Fatal error: exception Failure(...)" backtrace
     line; catch them for a clean one-line message and the same code. *)
  | Failure m as e ->
      Printf.eprintf "%s%s\n" (at (Srcloc.loc_of_exn e)) m; exit 2
