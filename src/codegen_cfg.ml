(* codegen_cfg.ml — CFG-driven code generator (Milestone 2, §7).

   Consumes a post-regalloc [Cfg.cfg_func] and produces a
   [(mcfunction_name, commands)] list. The first pair is the top-level function body; the
   remaining pairs are helper mcfunctions (save/restore frames for non-tail
   calls, per-array macro getters for dynamic array indexing).

   Read-only over the CFG: no mutation, no liveness, no regalloc. The caller
   is responsible for having already run regalloc so that [cfg.slot_count] is
   populated and all instruction operands are physical slot names
   (["$rN"], ["param_N"], ["$ret"], ["$arr_result"]).

   Emission strategy is reverse postorder from [cfg.entry]. Each block
   carries a pre-computed guard chain in [block.guards] (established during
   [Cfg_build]); every command emitted for an instruction in block [B] is
   wrapped with an [execute if/unless] prefix composed from that chain, so
   the driver does not need to maintain a runtime guard stack. *)

open Cfg
open Codegen_helpers

(* Build the [execute ... ] prefix for a guard chain. Returns the empty
   string when the chain is empty, otherwise a string that ends in a single
   trailing space and does NOT include the terminating [run ]. Emission
   sites decide whether to append [run <inner>] or emit [inner] verbatim. *)
let build_guard_prefix (gs : (vreg * polarity) list) : string =
  if gs = [] then ""
  else begin
    let buf = Buffer.create 64 in
    Buffer.add_string buf "execute ";
    List.iter
      (fun (c, p) ->
        let kw = match p with Pos -> "if" | Neg -> "unless" in
        Buffer.add_string buf
          (Printf.sprintf "%s score %s %s matches 1 " kw c obj_name))
      gs;
    Buffer.contents buf
  end

(* Wrap a raw inner command with a pre-built guard prefix. When the inner
   command itself starts with [execute ], Minecraft's chained [execute]
   form handles nesting: [execute if ... run execute store ...] is valid
   and is exactly how the legacy codegen currently emits guarded array
   reads. We always just concat [prefix ^ "run " ^ inner]. *)
let wrap_cmd (prefix : string) (inner : string) : string =
  if prefix = "" then inner
  else prefix ^ "run " ^ inner

(* ---- per-instruction lowering ---- *)

(* One line of the function's main file, recorded with its guard chain
   rather than pre-rendered, so that [assemble_output] can either render
   it flat (every line carries its full `execute if/unless …` chain) or
   outline guarded runs into their own files ([outline_arms]). *)
type entry =
  | Cmd  of (vreg * polarity) list * string * bool
      (* guard chain, inner cmd, hot: a call that can recurse back into
         this function — see [outline_arms] *)
  | Mark of string                           (* `# file:line`, unguarded *)

(* Mutable state that [emit] threads through the block walk. All of it is
   local to a single [emit] call; nothing persists across calls. *)
type state = {
  cfg              : cfg_func;
  liveness         : Liveness.instr_liveness;
    (* re-computed at the start of [emit] over the post-regalloc CFG, so
       per_instr sets contain physical slot names. Used to compute the
       narrow save/restore set at each ICall. *)
  mutable main_cmds   : entry list;       (* reversed; flipped at end *)
  mutable helpers     : (string * string list) list;  (* reversed *)
  mutable helper_ctr  : int;
  mutable arm_ctr     : int;
  recursive_call      : string -> bool;
    (* does a call to this callee (transitively) reach this function?
       Supplied by codegen.ml from the whole-program fn_table. *)
    (* counter for [<fname>__arm<N>] files minted by [outline_arms] *)
  clobbers            : string option -> string -> bool;
    (* 3b call windows: can a call to [Some f] / a closure application
       [None] write this slot? Slots it cannot write need no save. *)
  emitted_macros   : (aid, unit) Hashtbl.t;
  emitted_setters  : (aid, unit) Hashtbl.t;
  (* Phase A: per-pool shared-macro-helper usage. Set the first time a
     function emits an IHeapGet / IHeapSet for that pool. After the
     block walk finishes, [emit] appends one [<pool>_get.mcfunction] /
     [<pool>_set.mcfunction] pair per flagged pool. Multiple functions
     will each emit their own copy; [main.ml] dedupes [all_files] by
     filename before writing. *)
  mutable heap_get_pools : Ast.heap_pool list;
  mutable heap_set_pools : Ast.heap_pool list;
  (* Phase B: per-field cons macro helper usage. Set the first time a
     function emits an IHead / ITail. After the block walk, [emit]
     appends [cons_head.mcfunction] / [cons_tail.mcfunction] once per
     flagged field. Dedupe is by filename in main.ml. *)
  cell_form : int * int -> Cell_share.form;
  mutable emit_obj_cell : bool;   (* some read copies its cell *)
  mutable emit_cons_head : bool;
  mutable emit_cons_tail : bool;
  (* Phase D / D5: ADT macro-getter usage. [emit_obj_tag] is set the
     first time an ITagGet fires; [obj_field_indices] collects the
     distinct field indices k for which an IFieldGet fired. After the
     block walk, [emit] appends [obj_tag.mcfunction] and one
     [obj_f<k>.mcfunction] per index. Dedupe is by filename in main.ml,
     same as cons_head/cons_tail. *)
  mutable emit_obj_tag : bool;
  mutable obj_field_indices : int list;
  (* Phase C: levels (k) for which IRegionExit fired in this function.
     After the block walk, [emit] appends the per-level truncation
     helpers [region_truncate_<k>_scratch.mcfunction] and
     [region_truncate_<k>_objpool.mcfunction] to [helpers]. Filename
     dedup in main.ml collapses the copies across functions. *)
  mutable region_exit_levels : int list;
  (* Phase C / C5: flagged when any IRegionExit with a TList return
     type fires in this function. Triggers emission of the shared
     level-independent stash/rebuild walker files — the walkers call
     cons_head / cons_tail internally, so emit_cons_head /
     emit_cons_tail are also flagged when this is set. *)
  mutable emit_region_walker_list : bool;
  (* Phase F / F5: whole-program closure-shape table (fname -> code),
     computed once in main.ml right after Closure_spec.run and threaded
     down through Codegen.compile_cfg_to_files. Only consulted by
     IClosureMake's lowering (to embed the right `code:<N>` in the cell
     literal); IApply's lowering never needs it — it dispatches through
     the shared mcaml:apply function, which reads $code from the cell
     itself at runtime. Defaults to Closure_layout.empty for callers
     that never construct a closure (every lookup would be dead code in
     that case, since no IClosureMake instruction could ever reach it). *)
  closure_layout : Closure_layout.t;
}

let fresh_helper_name (st : state) : string =
  st.helper_ctr <- st.helper_ctr + 1;
  Printf.sprintf "%s_call%d" st.cfg.fname st.helper_ctr

(* Record a helper file. Prepended; the List.rev at assembly time
   restores emission order. *)
let add_helper (st : state) (name : string) (body : string list) : unit =
  st.helpers <- (name, body) :: st.helpers

(* Add-if-absent for the small flag lists recording which shared helper
   files this function needs (pools, field indices, region levels). *)
let cons_uniq x xs = if List.mem x xs then xs else x :: xs

let ensure_macro_helper (st : state) (id : aid) : unit =
  if not (Hashtbl.mem st.emitted_macros id) then begin
    Hashtbl.add st.emitted_macros id ();
    add_helper st (Printf.sprintf "%s_get" id) [macro_helper_body id]
  end

let ensure_macro_setter (st : state) (id : aid) : unit =
  if not (Hashtbl.mem st.emitted_setters id) then begin
    Hashtbl.add st.emitted_setters id ();
    add_helper st (Printf.sprintf "%s_set" id) [macro_setter_body id]
  end

let push_cmd (st : state) (guards : (vreg * polarity) list) (inner : string) : unit =
  st.main_cmds <- Cmd (guards, inner, false) :: st.main_cmds

(* Flag the most recently pushed command (a call dispatch) as hot. *)
let mark_last_hot (st : state) : unit =
  match st.main_cmds with
  | Cmd (g, s, _) :: rest -> st.main_cmds <- Cmd (g, s, true) :: rest
  | _ -> ()

let push_cmds (st : state) (prefix : (vreg * polarity) list) (cmds : string list) : unit =
  List.iter (fun c -> push_cmd st prefix c) cmds

(* Shared tail of the ICall/IApply lowerings: copy $ret into the call's
   dest, unless there is no dest or the dest IS $ret. *)
let push_ret_copy (st : state) (prefix : (vreg * polarity) list) (d_opt : vreg option) : unit =
  match d_opt with
  | Some d when d <> "$ret" -> push_cmd st prefix (cmd_score_copy d "$ret")
  | _ -> ()

(* Reserved-vreg predicate for filtering save/restore sets. We never save
   reserved slots: $ret carries the return value (and is overwritten by
   the call anyway), $arr_result is a transient scratch slot used by macro
   helpers, and param_N is set per-call so its old value is meaningless.
   This is [Cfg.is_reserved] ($ret, $arr_result, $tick_iters, $ref_*,
   strict param_N) extended with codegen-only runtime slots. *)
let is_reserved_slot (s : string) : bool =
  Cfg.is_reserved s ||
  s = "$scratch_next" || s = "$permheap_next" || s = "$objpool_next" ||
  s = "$arr_idx" ||
  (* Phase C §4.1: region save slots, one pair per nesting level
     (permheap intentionally not snapshotted per §4.4). v1 caps at
     4 levels (k ∈ [0,3]); cfg_build fails loudly above that. *)
  s = "$region_save_0_scratch" || s = "$region_save_0_objpool" ||
  s = "$region_save_1_scratch" || s = "$region_save_1_objpool" ||
  s = "$region_save_2_scratch" || s = "$region_save_2_objpool" ||
  s = "$region_save_3_scratch" || s = "$region_save_3_objpool" ||
  (* C5 deep-copy walker scratch slots (shared across levels). *)
  s = "$wr_h" || s = "$wr_cache_h" || s = "$wr_prev" || s = "$wr_tmp_h" ||
  (* Phase N / N6: Q16.16 fmul scratch. $c256 holds the literal 256 so
     the pre-shift lowering can use `/=` against a scoreboard operand
     (scoreboard-operation has no immediate-int form). $fmul_t is the
     destructible scratch copy of the second operand so v2 stays live
     for any consumer after the FMult instruction. *)
  s = "$c256" || s = "$fmul_t" ||
  (* Phase F / F5: apply-dispatch scratch. $code holds the closure
     cell's shape discriminant during mcaml:apply's dispatch; the
     $apply_arg_* bank stages a call site's own (non-captured)
     arguments ahead of the runtime-resolved capture-count offset (see
     codegen_helpers.ml's cmd_apply / apply_dispatch_trampoline_body
     doc comments). Prefix-matched like $ref_ below since the count is
     a whole-program constant (K_max_apply_args) sized by
     closure_layout.ml, not a small fixed set like the region levels. *)
  s = "$code" ||
  String.starts_with ~prefix:"$apply_arg_" s

(* Compute the slots that must be saved across an ICall at position [i] in
   block [b]. Equals [live_after(b, i) \ {dest_of_call} \ reserved_slots],
   minus the slots the call target cannot write ([st.clobbers], 3b call
   windows; everything by default).
   The dest is excluded because the call's $ret value will overwrite it
   immediately after the helper returns; saving the old value is wasted
   work. Reserved slots are excluded because their semantics is managed
   elsewhere. The result is sorted alphabetically so the helper file's
   field-name assignments are deterministic across runs. *)
let slots_live_across_call
    ?(all = false) (st : state) (b : block) (i : int) (d_opt : vreg option)
    (target : string option) : string list =
  let live_after = st.liveness.Liveness.per_instr.(b.label).(i) in
  let live = match d_opt with
    | Some d -> Liveness.VSet.remove d live_after
    | None -> live_after
  in
  Liveness.VSet.fold
    (fun s acc ->
       if is_reserved_slot s || (not all && not (st.clobbers target s)) then acc
       else s :: acc)
    live []
  |> List.sort compare

(* Inside a guarded block every guard condition's value is known: 1 for
   an `if`, 0 for an `unless` (booleans are 0/1). A saved slot that is
   one of them is set again after the call — one command instead of a
   save and a restore through the frame. Returns (slots that still need
   the frame, slots with their known values). *)
let no_guard_remat = pass_disabled "MCAML_NO_GUARD_REMAT"

let split_known (prefix : (vreg * polarity) list) (slots : string list)
  : string list * (string * int) list =
  if no_guard_remat then (slots, [])
  else
    List.partition_map (fun s ->
      match List.assoc_opt s prefix with
      | Some Pos -> Right (s, 1)
      | Some Neg -> Right (s, 0)
      | None -> Left s) slots

(* 3b: a call that needed a save/restore helper before slot windows but
   needs no save now. If it is guarded it still goes through a frameless
   [_callN] helper holding just the dispatch (param sets + call), as the
   frame helper did. Under the measured chain model (sim.py, 2c) every
   line of a guarded run pays its execute subcommands even when the
   guard fails, so inlining n param sets + the call would charge
   (n+1)*g on a skipped branch and about (n+1)*(g+1) on a taken one, vs
   g and g+n+2 for the helper (g = guard subcommands). Unguarded calls
   are inlined. *)
let frameless_helper (st : state) (prefix : (vreg * polarity) list)
    (b : block) (i : int) (d_opt : vreg option) (target : string option) : bool =
  prefix <> [] && slots_live_across_call ~all:true st b i d_opt target <> []

(* Lower a single instruction to zero or more guarded commands and append
   them to [st.main_cmds]. [prefix] is the guard-chain prefix for the
   containing block. [b] and [i] are the containing block and the
   instruction's index within it; needed only for ICall to look up the
   live-across set. *)
(* A region's result must be copied out of its arena; only primitives
   and int lists have a copy walker. *)
let region_ret_error (st : state) (ty : string) =
  Srcloc.at_site (Printf.sprintf "region in %s: %s" st.cfg.fname ty) @@ fun () ->
  failwith @@ Printf.sprintf
    "in function '%s': a region (fun () -> ...) cannot return a value \
     of type %s — only int, bool, unit and int list results can leave a \
     region; reduce the result to one of those inside the region"
    (Srcloc.user_fun st.cfg.fname) ty

(* A read of [field] of cell [c] into [d], in the form Cell_share chose;
   [single] emits the one with its own macro getter. *)
let read_cell st prefix site d c field single =
  let read () = push_cmd st prefix (cmd_cell_read d field) in
  match st.cell_form site with
  | Cell_share.Single -> single ()
  | Cell_share.Shared -> read ()
  | Cell_share.Copy ->
      st.emit_obj_cell <- true;
      push_cmds st prefix (cmd_cell_copy c);
      read ()

let emit_instr (st : state) (prefix : (vreg * polarity) list) (b : block) (i : int) (instr : instr) : unit =
  match instr with
  | IConst (d, k) ->
      push_cmd st prefix (cmd_score_set d k)
  | ICopy (d, s) when d = s ->
      ()                                (* self-copy elided *)
  | ICopy (d, s) ->
      push_cmd st prefix (cmd_score_copy d s)
  | ICommand s ->
      push_cmd st prefix s
  | IMark l ->
      (* Debug-info comment: never guard-wrapped (vanilla drops `#`
         lines at load, so they cost nothing at runtime). *)
      st.main_cmds <-
        Mark (Printf.sprintf "# %s:%d" l.Srcloc.file l.Srcloc.line)
        :: st.main_cmds
  | IBinOp (d, op, a, b') ->
      push_cmds st prefix (cmd_score_binop d op a b')
  | ICall (d_opt, f, args) ->
      let slots = slots_live_across_call st b i d_opt (Some f) in
      if slots = [] && frameless_helper st prefix b i d_opt (Some f) then begin
        let helper = fresh_helper_name st in
        add_helper st helper (cmd_tail_jump f args);
        push_cmd st prefix (Printf.sprintf "function mcaml:%s" helper)
      end else if slots = [] then
        (* Direct call: no slots live across the call (either because nothing
           is live downstream or because the only thing live IS the call's
           dest, which we don't need to save). Emit param sets + function
           call inline; no helper file. *)
        push_cmds st prefix (cmd_tail_jump f args)
      else begin
        let helper = fresh_helper_name st in
        let slots, known = split_known prefix slots in
        add_helper st helper
          (cmd_call_helper_body ~slots ~known
             ~call_cmds:(cmd_tail_jump f args));
        push_cmd st prefix (Printf.sprintf "function mcaml:%s" helper)
      end;
      if st.recursive_call f then mark_last_hot st;
      push_ret_copy st prefix d_opt
  | IArrLitConst (id, ints) ->
      ensure_macro_helper st id;
      push_cmd st prefix (cmd_arr_lit_const id ints)
  | IArrLitDyn (id, temps) ->
      ensure_macro_helper st id;
      push_cmds st prefix (cmd_arr_lit_dyn id temps)
  | IArrGetStatic (d, id, k) ->
      ensure_macro_helper st id;
      push_cmd st prefix (cmd_arr_get_static d id k)
  | IArrGet (d, id, idx) ->
      ensure_macro_helper st id;
      push_cmds st prefix (cmd_arr_get d id idx)
  | IArrSetStatic (id, k, v) ->
      push_cmd st prefix (cmd_arr_set_static id k v)
  | IArrSet (id, idx, v) ->
      ensure_macro_setter st id;
      push_cmds st prefix (cmd_arr_set id idx v)
  | IHeapAllocConst (d, p, n) ->
      push_cmds st prefix (cmd_heap_alloc_const d p n)
  | IHeapGet (d, p, base, idx) ->
      st.heap_get_pools <- cons_uniq p st.heap_get_pools;
      push_cmds st prefix (cmd_heap_get d p base idx)
  | IHeapSet (p, base, idx, v) ->
      st.heap_set_pools <- cons_uniq p st.heap_set_pools;
      push_cmds st prefix (cmd_heap_set p base idx v)
  | IHeapAlloc _ ->
      Srcloc.at_site ("array_make in " ^ st.cfg.fname) @@ fun () ->
      failwith
        (Printf.sprintf
           "in function '%s': array_make(n, 0) needs an integer literal \
            length for now (a length computed at run time is not \
            supported yet) — write e.g. array_make(8, 0)"
           (Srcloc.user_fun st.cfg.fname))
  | IClosureMake (d, fname, caps) ->
      let code = Closure_layout.code_of st.closure_layout fname in
      push_cmds st prefix (cmd_closure_make d code caps)
  | IApply (d_opt, cl, args) ->
      (* Same save/restore obligation as ICall (§7 above): physical
         scoreboard slots are one flat global namespace, so dispatching
         through mcaml:apply into an arbitrary lifted lambda helper can
         clobber any of THIS function's other live slots exactly like an
         ordinary function call can — the lambda helper has no idea it's
         being invoked via apply and freely reuses $r0, $r1, ... for its
         own locals. Missing this save/restore was caught empirically:
         a self-tail loop forwarding a captured closure across its own
         back-edge silently clobbered the carried closure handle on the
         second iteration (a real bug found and fixed while adding F5's
         escaping-shape test coverage, not a hypothetical). *)
      let slots = slots_live_across_call st b i d_opt None in
      if slots = [] && frameless_helper st prefix b i d_opt None then begin
        let helper = fresh_helper_name st in
        add_helper st helper (cmd_apply cl args);
        push_cmd st prefix (Printf.sprintf "function mcaml:%s" helper)
      end else if slots = [] then
        push_cmds st prefix (cmd_apply cl args)
      else begin
        let helper = fresh_helper_name st in
        let slots, known = split_known prefix slots in
        add_helper st helper
          (cmd_call_helper_body ~slots ~known
             ~call_cmds:(cmd_apply cl args));
        push_cmd st prefix (Printf.sprintf "function mcaml:%s" helper)
      end;
      push_ret_copy st prefix d_opt
  | ICons (d, h, t) ->
      push_cmds st prefix (cmd_cons d h t)
  | IHead (d, c) ->
      read_cell st prefix (b.label, i) d c "h" (fun () ->
        st.emit_cons_head <- true;
        push_cmds st prefix (cmd_cons_head d c))
  | ITail (d, c) ->
      read_cell st prefix (b.label, i) d c "t" (fun () ->
        st.emit_cons_tail <- true;
        push_cmds st prefix (cmd_cons_tail d c))
  | IAdtAlloc (d, tag, args) ->
      push_cmds st prefix (cmd_adt_alloc d tag args)
  | ITagGet (d, c) ->
      read_cell st prefix (b.label, i) d c "tag" (fun () ->
        st.emit_obj_tag <- true;
        push_cmds st prefix (cmd_obj_tag_get d c))
  | IFieldGet (d, c, k) ->
      read_cell st prefix (b.label, i) d c (Printf.sprintf "f%d" k) (fun () ->
        st.obj_field_indices <- cons_uniq k st.obj_field_indices;
        push_cmds st prefix (cmd_obj_field_get d c k))
  | IRegionEnter k ->
      push_cmds st prefix (cmd_region_enter k)
  | IRegionExit (k, ret, ret_typ) ->
      st.region_exit_levels <- cons_uniq k st.region_exit_levels;
      (* Dispatch on the return type from cfg_build. Primitive returns
         use the 2-command C4 path; TList TInt returns run the stash+
         truncate+rebuild Strategy-B walker from C5; other heap types
         are not supported in v1 and fail loudly. *)
      (match ret_typ with
       | Ast.TInt | Ast.TBool | Ast.TUnit ->
           push_cmds st prefix (cmd_region_exit_primitive k)
       | _ when ret = None ->
           (* The region's value is discarded (`region (...); e`):
              nothing leaves the arena, so any result type exits like
              a primitive one. *)
           push_cmds st prefix (cmd_region_exit_primitive k)
       | Ast.TList Ast.TInt ->
           (match ret with
            | None -> assert false  (* handled above *)
            | Some r ->
                st.emit_region_walker_list <- true;
                (* Walker body calls cons_head / cons_tail to read
                   child cells, so those macro helpers must also be
                   emitted in this function's helper set. *)
                st.emit_cons_head <- true;
                st.emit_cons_tail <- true;
                push_cmds st prefix (cmd_region_exit_list_int k r))
       | Ast.TArrDyn _ ->
           region_ret_error st "darr"
       | Ast.TAdt _ ->
           (* Phase D / D5 settled decision: no generic tag-preserving
              deep-copy walker yet. Same v1 posture as TArrDyn. *)
           region_ret_error st (Typing_unify.string_of_typ ret_typ)
       | _ ->
           region_ret_error st (Typing_unify.string_of_typ ret_typ))

(* Lower a terminator. Only [TTail] produces commands; the others are
   structural and get emitted as nothing.

   Self-tail retargeting (M4 §2 LICM split). When the function has a
   non-empty [preheader_instrs] list, codegen splits it into a wrapper
   file [<fname>.mcfunction] and a body file [<fname>__body.mcfunction]
   (see [emit] below). [TTail (fname, _)] re-entries inside the body
   must skip the wrapper's hoisted preheader code, so we retarget them
   to [<fname>__body]. External callers that issue [function
   mcaml:<fname>] still hit the wrapper, which runs the preheader once
   and then dispatches to the body. *)
let emit_term (st : state) (prefix : (vreg * polarity) list) (t : terminator) : unit =
  match t with
  | TRet | TJump _ | TBranch _ | TUnreachable -> ()
  | TTail (f, args) ->
      let target =
        if f = st.cfg.fname && st.cfg.preheader_instrs <> []
        then f ^ "__body"
        else f
      in
      (* The dispatch itself is emitted as `return run function …`, NOT a
         bare `function …`. A bare dispatch does not terminate this
         function: when the callee returns, Minecraft resumes at the next
         line of THIS file — the other match arms / merge blocks that
         follow the tail dispatch in emission order. Those lines are
         guarded by conds whose physical slots the callee just clobbered
         (a TTail has no save/restore helper by design), so they can
         re-execute with stale truth values and corrupt $ret or any slot
         they write (observed: count_leaves_tco under MCAML_NO_M3A
         returned 2 instead of 5; optimized builds survived only because
         their exit arms happened to be idempotent under re-execution).
         `return run` (MC 1.20.5+, same baseline as tick_guard's
         `return 0`) makes the dispatch atomically terminate the caller
         frame, which also stops mid-loop tick_guard yields from
         replaying every ancestor's exit arm during unwind. *)
      let cmds =
        let jump = match args with
          | cl :: args when f = apply_target -> cmd_apply cl args
          | _ -> cmd_tail_jump target args in
        match List.rev jump with
        | dispatch :: rest_rev ->
            List.rev (("return run " ^ dispatch) :: rest_rev)
        | [] -> []
      in
      push_cmds st prefix cmds

(* ---- block walk ---- *)

let emit_block (st : state) (b : block) : unit =
  if block_is_reachable st.cfg b then begin
    let prefix = b.guards in
    List.iteri (fun i instr -> emit_instr st prefix b i instr) b.instrs;
    emit_term st prefix b.term
  end

(* ---- entry point ---- *)

(* Append the shared macro-helper files whose usage this function
   flagged during block emission (pools, cons fields, ADT getters,
   region truncation/walkers). Every filename here is global —
   identical across functions — so main.ml's filename dedupe collapses
   the copies produced by multiple functions. *)
let append_flagged_helpers (st : state) : unit =
  (* Phase A: per-pool shared macro helpers. *)
  List.iter (fun p ->
    add_helper st (Printf.sprintf "%s_get" (pool_name p)) [pool_get_body p]
  ) st.heap_get_pools;
  List.iter (fun p ->
    add_helper st (Printf.sprintf "%s_set" (pool_name p)) [pool_set_body p]
  ) st.heap_set_pools;
  (* Phase B: cons-cell macro helpers. *)
  if st.emit_obj_cell then add_helper st "obj_cell" [obj_cell_body];
  if st.emit_cons_head then add_helper st "cons_head" [cons_head_body];
  if st.emit_cons_tail then add_helper st "cons_tail" [cons_tail_body];
  (* Phase D / D5: ADT macro getters — one obj_tag plus one obj_f<k>
     per distinct field index this function read. *)
  if st.emit_obj_tag then add_helper st "obj_tag" [obj_tag_body];
  List.iter (fun k ->
    add_helper st (Printf.sprintf "obj_f%d" k) [obj_field_body k]
  ) (List.sort compare st.obj_field_indices);
  (* Phase C: per-level truncation helpers, one scratch and one
     objpool helper per level observed in this function. *)
  List.iter (fun k ->
    add_helper st (Printf.sprintf "region_truncate_%d_scratch" k)
      (region_truncate_scratch_body k);
    add_helper st (Printf.sprintf "region_truncate_%d_objpool" k)
      (region_truncate_objpool_body k)
  ) st.region_exit_levels;
  (* Phase C / C5: TList-return walker helpers. Level-independent —
     the stash walker walks the child chain and the rebuild walker
     empties region_tmp objpool into the parent objpool, neither
     referencing the per-level save slots. *)
  if st.emit_region_walker_list then begin
    add_helper st "region_walker_list_stash" region_walker_list_stash_body;
    add_helper st "region_walker_list_rebuild" region_walker_list_rebuild_body
  end

(* ---- guarded-arm outlining (MCAML_OUTLINE_ARMS=1, prototype) ----

   Vanilla charges a command against maxCommandChainLength for every
   line it reaches, including an `execute if … run …` whose guard fails.
   The flat layout therefore pays for BOTH arms of every if/else. This
   transform moves a maximal run of consecutive lines that share a guard
   head into its own file [<fname>__arm<N>] and leaves a single
   `execute <common guard prefix> run function mcaml:<fname>__arm<N>` in
   its place: a skipped arm of k lines costs 1 command instead of k; a
   taken arm costs k+1. Inside the arm file the already-tested prefix is
   stripped from every line, so nested arms get shorter chains and can
   be outlined recursively.

   The arm file shares the caller's scoreboard slots (`$rN` are global
   scores), so no frame save/restore is needed: it is a jump, not a call.

   Semantics. The flat file re-tests the guard on every line; the
   outlined form tests it once. These agree as long as no line of the
   run writes a guard slot, which liveness's guard-chain pinning already
   guarantees (a cond is live across every block it guards, so regalloc
   never reuses its slot there). [writes_slot] re-checks it defensively
   and declines the run if violated.

   A run is NOT outlined (it is emitted inline with its full chain, its
   sub-runs still eligible) when:
   - it contains a `return` (TTail's `return run function …`, region
     helpers' `return 0`): inside an arm file that would return from the
     arm only and the parent would resume its next lines — the exact
     fall-through hazard `return run` exists to prevent. This also keeps
     TCO loop bodies inline, which is the profitable choice anyway: the
     body arm is taken on every iteration but the last, so outlining it
     would add one command per iteration;
   - it contains exactly one hot call — one whose callee can reach this
     function again (self or mutual non-tail recursion). That is linear
     recursion: the recursive arm is taken at every level but the last,
     so, as with loop bodies, outlining it costs a command per level
     and saves only on the single base case. With two or more recursive
     call sites (tree recursion: fib, tree walks) base cases are about
     half of all invocations, so outlining the recursive arm wins and
     the run stays eligible;
   - it has fewer than [outline_min] commands (default 2);
   - it is too big to fit in one tick_split chunk: tick_split never
     splits an arm file (its caller would resume before a scheduled
     continuation ran), so outlining a run that big would lose a cut
     the flat layout could make. A run whose flat chain cost exceeds
     budget - 2 stays inline (callees have no files yet, so their cost
     is not counted: the cap is approximate for arms full of calls).
     With line-count budgets (Tick_split.by_lines): an arm file plus its
     nested arms holds at most 2k lines for k commands, so runs with
     2k > budget - 2 stay inline.

   Debug-info invariant: `# file:line` markers adopt the guard chain of
   the next command and never count toward a run's size, so the set of
   runs, their names and their contents are identical with markers
   stripped. *)

let outline_enabled () =
  try Sys.getenv "MCAML_OUTLINE_ARMS" = "1" with Not_found -> false

let outline_min () =
  try int_of_string (Sys.getenv "MCAML_OUTLINE_MIN") with _ -> 2

let contains_sub (s : string) (sub : string) : bool =
  let n = String.length s and m = String.length sub in
  let rec go i = i + m <= n && (String.sub s i m = sub || go (i + 1)) in
  go 0

let writes_slot (inner : string) (slot : vreg) : bool =
  List.exists (fun pat -> contains_sub inner (pat ^ slot ^ " "))
    [ "players set "; "players operation "; "players add ";
      "players remove "; "players reset ";
      "store result score "; "store success score " ]

(* A `cmd!`'s line keeps the position of its source text, so that
   Warn.check_executor can point at it. *)
let wrap_line prefix (s : string) : string =
  Srcloc.rename_use ~src:s (wrap_cmd prefix s)

let render_flat (entries : entry list) : string list =
  List.map (function
    | Cmd (g, s, _) -> wrap_line (build_guard_prefix g) s
    | Mark s -> s) entries

let outline_arms (st : state) (entries : entry list) : string list =
  let min_k = outline_min () in
  let max_cost = Tick_split.budget () - 2 in
  let small_enough cmds =
    if Tick_split.by_lines () then List.length cmds <= max_cost / 2
    else
      List.fold_left (fun acc (g, s) ->
        acc + List.length g + Cost.cmd_cost s) 0 cmds <= max_cost
  in
  (* Markers adopt the guards of the next command (or [] when trailing). *)
  let items =
    fst (List.fold_right (fun e (acc, next_g) ->
      match e with
      | Cmd (g, _, _) -> ((g, e) :: acc, g)
      | Mark _ -> ((next_g, e) :: acc, next_g))
      entries ([], []))
  in
  let rec drop n l = if n = 0 then l else drop (n - 1) (List.tl l) in
  let rec common a b = match a, b with
    | x :: a', y :: b' when x = y -> x :: common a' b'
    | _ -> [] in
  let fresh () =
    let n = st.arm_ctr in
    st.arm_ctr <- n + 1;
    Printf.sprintf "%s__arm%d" st.cfg.fname n
  in
  (* [extra]: guards of enclosing runs that were emitted inline (not
     outlined) and so must still be re-tested on every line. Items'
     guards are relative to the current file. *)
  let rec render extra items =
    match items with
    | [] -> []
    | ([], e) :: rest ->
        let line = match e with
          | Cmd (_, s, _) -> wrap_line (build_guard_prefix extra) s
          | Mark s -> s in
        line :: render extra rest
    | ((g1 :: _), _) :: _ ->
        let rec span acc = function
          | ((h :: _), _ as it) :: tl when h = g1 -> span (it :: acc) tl
          | tl -> (List.rev acc, tl) in
        let run, rest = span [] items in
        let cmds = List.filter_map (function
          | (g, Cmd (_, s, _)) -> Some (g, s) | (_, Mark _) -> None) run in
        let p = match cmds with
          | (g, _) :: tl -> List.fold_left (fun p (g, _) -> common p g) g tl
          | [] -> [g1] in
        let np = List.length p in
        let run' = List.map (fun (g, e) -> (drop np g, e)) run in
        let ok =
          List.length cmds >= min_k
          && small_enough cmds
          && not (List.exists (fun (_, s) -> contains_sub s "return ") cmds)
          && List.length (List.filter (function
                    | (_, Cmd (_, _, hot)) -> hot | _ -> false) run) <> 1
          && not (List.exists (fun (_, s) ->
                    List.exists (fun (c, _) -> writes_slot s c) p) cmds)
        in
        let head =
          if ok then begin
            let name = fresh () in
            let body = render [] run' in
            add_helper st name body;
            [ wrap_cmd (build_guard_prefix (extra @ p))
                ("function mcaml:" ^ name) ]
          end else render (extra @ p) run'
        in
        head @ render extra rest
  in
  render [] items

(* Assemble the final (filename, commands) list from the emitted state. *)
let assemble_output (st : state) (cfg : cfg_func) : (string * string list) list =
  let body_entries = List.rev st.main_cmds in
  let body_cmds =
    if outline_enabled () then outline_arms st body_entries
    else render_flat body_entries
  in
  if cfg.preheader_instrs = [] then
    (cfg.fname, body_cmds) :: List.rev st.helpers
  else begin
    (* M4 §2 LICM split. Emit the hoisted preheader instructions into a
       fresh wrapper file [<fname>.mcfunction] that ends in a function
       call to [<fname>__body], then emit the actual function body into
       [<fname>__body.mcfunction]. The wrapper has an empty guard chain
       (it's the function entry by definition). The dummy block argument
       is unused — emit_instr only consults [b]/[i] for ICall, which v1
       LICM never hoists. *)
    st.main_cmds <- [];
    let dummy_block = make_block (-1) in
    List.iteri (fun i instr ->
      emit_instr st [] dummy_block i instr) cfg.preheader_instrs;
    let wrapper_cmds = render_flat (List.rev st.main_cmds) in
    let body_name = cfg.fname ^ "__body" in
    let wrapper_full =
      wrapper_cmds @ [Printf.sprintf "function mcaml:%s" body_name]
    in
    (cfg.fname, wrapper_full)
    :: (body_name, body_cmds)
    :: List.rev st.helpers
  end

let emit ?(closure_layout = Closure_layout.empty)
    ?(recursive_call = fun _ -> false)
    ?(clobbers = fun _ _ -> true) (cfg : cfg_func)
    : (string * string list) list =
  let liveness = Liveness.analyze cfg in
  let st = {
    cfg;
    liveness;
    main_cmds   = [];
    helpers     = [];
    helper_ctr  = 0;
    arm_ctr     = 0;
    recursive_call;
    clobbers;
    emitted_macros = Hashtbl.create 8;
    emitted_setters = Hashtbl.create 8;
    heap_get_pools = [];
    heap_set_pools = [];
    cell_form = Cell_share.analyze cfg;
    emit_obj_cell = false;
    emit_cons_head = false;
    emit_cons_tail = false;
    emit_obj_tag = false;
    obj_field_indices = [];
    region_exit_levels = [];
    emit_region_walker_list = false;
    closure_layout;
  } in
  let order = reverse_postorder cfg in
  List.iter (fun l -> emit_block st cfg.blocks.(l)) order;
  append_flagged_helpers st;
  assemble_output st cfg
