(* mutual_tail.ml — tail calls to OTHER functions (PRODUCTION_PLAN 3a).

   Tco.optimize_tail only turns SELF tail calls into [KLoop]/[TTail]. A
   tail call to another function (even/odd mutual recursion, a wrapper
   forwarding to a worker) stays an [ICall] and is lowered like any
   non-tail call: when some guard slot is still live the call goes
   through a [<fname>_callN] save/restore helper, which pushes a frame on
   [mcaml:stk frames] and keeps the caller's file open until the callee
   returns. Mutual recursion of depth N then costs N stack frames and N
   nested function frames, and every level re-pays the save/restore
   chain — deep even/odd overruns maxCommandChainLength long before a
   self loop of the same depth would.

   This pass rewrites such a call into a [TTail (callee, args)]
   terminator. codegen_cfg lowers it exactly like a self tail call —
   [param_i := arg_i] then [return run function mcaml:<callee>] — so the
   caller's frame ends at the dispatch: no helper file, no NBT frame, no
   live slot to save (nothing of this function runs after the callee).

   Shape recognized (post-optimize, pre-regalloc, so after every pass
   that relies on "TTail is a self loop" — LICM, SR, unroll, SROA,
   Closure_spec — has already run):

     block b:  …; ICall (None | Some "$ret", g, args); <tail>   term T
     T = TRet, or TJump c where c's instrs are all <tail> and c's term
     is again TRet / TJump (followed to the end, at most one visit per
     block).

   <tail> instructions may be [IMark]s (ignored, so a debug build makes
   the same decision — CLAUDE.md debug-info invariant) and [ICopy]s that
   only shuffle the call's result: we track the set of vregs holding the
   callee's $ret, and at the final TRet [$ret] must still be in it. A
   copy into any other reserved slot ([$ref_*] cells, param_N, …) is a
   visible side effect and declines the rewrite; copies into ordinary
   vregs are dead at TRet and are dropped with the call. Anything else
   (region exits, stores, commands) declines too, which is what keeps
   region bodies' calls ordinary.

   Declined callers:
   - [g = cfg.fname]: self calls are TCO's job; a TTail to self would
     be taken for a loop by tick_guard (main.ml has_self_tail).
   - functions with a reachable self [TTail]: tick_guard appends the
     [$tick_iters_<f>] reset to the END of the entry file for the
     natural-exit frame; a `return run` exit would skip it and leave a
     stale budget for the next invocation.
   - [~epilogue:true] (main.ml: a public entry of a dyn-heap program),
     whose file gets the DYNMEM §4.4 arena reset appended at its end
     for the same reason.
   - templates (never emitted), and callees that are not a known
     non-template function of matching arity.

   The interactions CLAUDE.md lists hold by construction: the dispatch
   is the same `return run function …` line a self TTail emits, so
   tick_split treats it like one (a cont slice simply ends there),
   arm outlining keeps it inline (runs containing `return ` are never
   outlined: a return inside an arm file would only leave the arm), and
   the callee's own tick guard / __cont chain behave exactly as when it
   is called from this function's own caller. [$ret] is written by the
   callee, as before.

   A tail call through a closure ([IApply] in the same position) becomes
   [TTail (Cfg.apply_target, closure :: args)] under the same rules and
   is emitted as the usual staging plus `return run function
   mcaml:apply …`: recursion that passes a continuation or a callback
   then needs no frame per level either.

   MCAML_NO_MUTUAL_TAIL=1 disables the pass (byte-identical to the
   pre-3a output). It is deliberately NOT tied to MCAML_O0: like TCO it
   decides whether deep recursion fits in the command chain at all, so
   it is a runtime-model choice rather than an optimization. *)

open Cfg

let disabled () =
  match Sys.getenv_opt "MCAML_NO_MUTUAL_TAIL" with
  | Some "1" -> true
  | _ -> false

(* Walk [instrs] (the instructions after the call) updating [held], the
   set of vregs holding the callee's return value. None = some
   instruction makes the rewrite unsafe. *)
let rec scan_tail (held : string list) (instrs : instr list) : string list option =
  match instrs with
  | [] -> Some held
  | IMark _ :: rest -> scan_tail held rest
  | ICopy (d, s) :: rest ->
      if d <> "$ret" && is_reserved d then None
      else
        let others = List.filter (fun v -> v <> d) held in
        scan_tail (if List.mem s held then d :: others else others) rest
  | _ -> None

(* Follow the terminator chain from a block whose instructions after the
   call have already been scanned into [held]. *)
let rec reaches_ret_with (cfg : cfg_func) (seen : int list) (held : string list)
    (t : terminator) : bool =
  match t with
  | TRet -> List.mem "$ret" held
  | TJump c when not (List.mem c seen) ->
      let blk = cfg.blocks.(c) in
      (match scan_tail held blk.instrs with
       | Some held -> reaches_ret_with cfg (c :: seen) held blk.term
       | None -> false)
  | _ -> false

let has_reachable_self_tail (cfg : cfg_func) : bool =
  Array.exists (fun b ->
    block_is_reachable cfg b
    && (match b.term with TTail (f, _) -> f = cfg.fname | _ -> false))
    cfg.blocks

(* Split [instrs] at its LAST ICall / IApply: Some (before, call, after). *)
let split_last_call (instrs : instr list) =
  let rec go before_rev = function
    | [] -> None
    | (ICall _ | IApply _ as c) :: rest ->
        (match go (c :: before_rev) rest with
         | Some r -> Some r
         | None -> Some (List.rev before_rev, c, rest))
    | i :: rest -> go (i :: before_rev) rest
  in
  go [] instrs

let callee_ok (fn_table : (string, cfg_func) Hashtbl.t) (self : string)
    (g : string) (nargs : int) : bool =
  g <> self
  && (match Hashtbl.find_opt fn_table g with
      | Some cg -> (not cg.is_template) && List.length cg.params = nargs
      | None -> false)

let run ~(fn_table : (string, cfg_func) Hashtbl.t) ?(epilogue = false)
    (cfg : cfg_func) : unit =
  if disabled () || epilogue || cfg.is_template
     || has_reachable_self_tail cfg then ()
  else
    Array.iter (fun (b : block) ->
      if block_is_reachable cfg b then
        let tail_ok d_opt after =
          (d_opt = None || d_opt = Some "$ret")
          && (match scan_tail ["$ret"] after with
              | Some held -> reaches_ret_with cfg [b.label] held b.term
              | None -> false) in
        let rewrite before after target args =
          (* Keep the trailing markers (debug builds only) ahead of the
             dispatch; the dropped copies are dead. *)
          let marks = List.filter (function IMark _ -> true | _ -> false) after in
          List.iter (fun s ->
            let sb = cfg.blocks.(s) in
            sb.preds <- List.filter (fun p -> p <> b.label) sb.preds)
            (succs b.term);
          b.instrs <- before @ marks;
          b.term <- TTail (target, args) in
        match split_last_call b.instrs with
        | Some (before, ICall (d_opt, g, args), after)
          when callee_ok fn_table cfg.fname g (List.length args)
               && tail_ok d_opt after ->
            rewrite before after g args
        | Some (before, IApply (d_opt, cl, args), after)
          when tail_ok d_opt after ->
            rewrite before after apply_target (cl :: args)
        | _ -> ())
      cfg.blocks
