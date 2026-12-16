(* licm.ml — Loop Invariant Code Motion (M4 §2).

   v1 scope. Hoists [IArrLitConst] (and [IArrLitDyn] when its temp
   operands are loop-invariant) out of every TCO'd self-recursive loop
   in the function. The plan §2 lists IConst/ICopy/IBinOp as also
   safe-to-hoist, but those have vreg destinations and would need
   regalloc to see them — which today only walks [cfg.blocks], not
   [cfg.preheader_instrs]. v1 deliberately restricts hoisting to
   no-vreg-destination instructions so the existing regalloc pass is
   unchanged. The IArrLitConst case is the standalone biggest LICM win
   the M1 stress tests flagged: e.g., dot4_loop's two array literal
   inits run N times today; after LICM they run once.

   Loop scope. Only loops whose header is the function entry block
   (i.e., TCO'd self-recursive loops produced by [tco.ml] from
   [for_lift.ml]'s helpers and from hand-written tail calls) are
   handled. These have no in-CFG entry edges to redirect, so we cannot
   construct a real preheader block in the CFG. Instead the hoisted
   instructions accumulate in [cfg.preheader_instrs] and codegen emits
   them in a wrapper file [<fname>.mcfunction] that runs once and then
   dispatches to [<fname>__body.mcfunction] (the body file). The body's
   [TTail (fname, _)] re-entries are retargeted to [<fname>__body] so
   they skip the hoisted code. See [codegen_cfg.ml] for the split.

   Soundness checks for v1 hoisting (only [IArrLit*]):
     - The header block has an empty guard chain. (True for the
       function entry by construction; we still assert it.)
     - The aid is not initialized by another instruction in the loop.
       Knormal mints unique aids per literal, so this is structurally
       guaranteed inside one function — but we still verify defensively
       by counting [IArrLit*] instructions per aid in the loop body.
     - For [IArrLitDyn], every temp it reads is defined OUTSIDE the
       loop (i.e., the values are loop-invariant).
     - Nothing in the loop writes the aid. Hoisting runs the init once
       per invocation instead of once per iteration, which is only
       equivalent if every iteration would otherwise see the freshly
       initialised contents: an [IArrSet]/[IArrSetStatic] in the loop
       body, or in any function a loop-body [ICall] can (transitively)
       reach — monomorphized array-param helpers write their caller's
       storage path directly — would otherwise persist into the next
       iteration. Closure applications ([IApply]), calls to functions
       missing from the table, and a missing table are treated as
       writing every aid.
     - The loop cannot re-enter its own function through a non-tail
       call in the loop body. The nested invocation's wrapper re-runs
       the preheader into the same (global) storage path, so the outer
       loop would resume with the inner invocation's array. (Scanning
       the reachable callees already sees the function's own writes;
       this also covers an [IArrLitDyn] whose operands differ between
       the invocations.)
     Tick-guard yields resume at [<fname>__body], which skips the
     preheader; that is sound because the hoisted array is never
     written inside the loop, so its contents stay valid across the
     yield. *)

open Cfg

(* Map: aid -> count of [IArrLit*] writes for that aid in the loop body. *)
let collect_arr_writes (cfg : cfg_func) (body : label list) : (aid, int) Hashtbl.t =
  let tbl = Hashtbl.create 8 in
  let bump id =
    let n = try Hashtbl.find tbl id with Not_found -> 0 in
    Hashtbl.replace tbl id (n + 1)
  in
  List.iter (fun l ->
    let b = cfg.blocks.(l) in
    List.iter (fun i ->
      match i with
      | IArrLitConst (id, _) | IArrLitDyn (id, _) -> bump id
      | _ -> ())
    b.instrs
  ) body;
  tbl

(* Set of vregs defined anywhere in the loop body. *)
let collect_loop_defs (cfg : cfg_func) (body : label list)
  : (vreg, unit) Hashtbl.t =
  let tbl = Hashtbl.create 16 in
  List.iter (fun l ->
    let b = cfg.blocks.(l) in
    List.iter (fun i ->
      match instr_def i with
      | Some d -> Hashtbl.replace tbl d ()
      | None -> ())
    b.instrs
  ) body;
  tbl

(* Aids the loop may store into during an iteration (beyond the
   [IArrLit*] inits counted by [collect_arr_writes]). [`All] when the
   set cannot be bounded: a closure application, a call into an
   unknown function, no function table, or a call that can reach the
   function itself again. *)
type stores = All | Aids of (aid, unit) Hashtbl.t

let loop_stores ?fn_table (cfg : cfg_func) (body : label list) : stores =
  let aids = Hashtbl.create 8 in
  let seen = Hashtbl.create 8 in
  let exception Unbounded in
  let rec scan_instr ~callee (i : instr) =
    match i with
    | IArrSet (id, _, _) | IArrSetStatic (id, _, _) ->
        Hashtbl.replace aids id ()
    | IArrLitConst (id, _) | IArrLitDyn (id, _) when callee ->
        Hashtbl.replace aids id ()
    | IApply _ -> raise Unbounded
    | ICall (_, f, _) -> visit f
    | _ -> ()
  and visit f =
    if f = cfg.fname then raise Unbounded;
    if not (Hashtbl.mem seen f) then begin
      Hashtbl.add seen f ();
      match fn_table with
      | None -> raise Unbounded
      | Some t ->
          (match Hashtbl.find_opt t f with
           | None -> raise Unbounded
           | Some (g : cfg_func) ->
               List.iter (scan_instr ~callee:true) g.preheader_instrs;
               Array.iter (fun (b : block) ->
                 List.iter (scan_instr ~callee:true) b.instrs;
                 (match b.term with
                  | TTail (h, _) when h <> g.fname -> visit h
                  | _ -> ())) g.blocks)
    end
  in
  try
    List.iter (fun l ->
      List.iter (scan_instr ~callee:false) cfg.blocks.(l).instrs) body;
    Aids aids
  with Unbounded -> All

let movable_v1 (defs : (vreg, unit) Hashtbl.t)
    (writes : (aid, int) Hashtbl.t) (stores : stores) (i : instr) : bool =
  let unstored id =
    match stores with All -> false | Aids t -> not (Hashtbl.mem t id)
  in
  match i with
  | IArrLitConst (id, _) ->
      (try Hashtbl.find writes id with Not_found -> 0) = 1
      && unstored id
  | IArrLitDyn (id, temps) ->
      (try Hashtbl.find writes id with Not_found -> 0) = 1
      && unstored id
      && List.for_all (fun u -> not (Hashtbl.mem defs u)) temps
  | _ -> false

let run_on_loop ?fn_table (cfg : cfg_func) (loop : Loop_detect.loop) : bool =
  if loop.header <> cfg.entry then false
  else begin
    let header_block = cfg.blocks.(loop.header) in
    if header_block.guards <> [] then false
    else begin
      let body = List.sort compare loop.body in
      let defs = collect_loop_defs cfg body in
      let writes = collect_arr_writes cfg body in
      let stores = loop_stores ?fn_table cfg body in
      let any_moved = ref false in
      let hoisted_acc : instr list ref = ref [] in
      List.iter (fun l ->
        let b = cfg.blocks.(l) in
        let kept = ref [] in
        List.iter (fun instr ->
          if movable_v1 defs writes stores instr then begin
            hoisted_acc := instr :: !hoisted_acc;
            any_moved := true
          end else
            kept := instr :: !kept
        ) b.instrs;
        b.instrs <- List.rev !kept
      ) body;
      if !any_moved then
        cfg.preheader_instrs <-
          cfg.preheader_instrs @ List.rev !hoisted_acc;
      !any_moved
    end
  end

let run ?fn_table (cfg : cfg_func) : bool =
  let idom = Dominators.compute cfg in
  let loops = Loop_detect.find_loops cfg idom in
  (* Innermost first; [find_loops] already sorts that way. *)
  List.fold_left
    (fun acc l -> let r = run_on_loop ?fn_table cfg l in r || acc)
    false loops
