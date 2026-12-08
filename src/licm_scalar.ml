(* licm_scalar.ml — LICM for scalar constants (optimizer plan P1).

   [Licm] (M4 §2) only hoists no-destination array literals, because a
   hoisted instruction with a vreg destination would live in
   [cfg.preheader_instrs], which regalloc does not walk. This pass covers
   the scalar case the same way strength reduction does: the hoisted
   value lives in a reserved [$ref_licm_<n>] carrier slot (identity-mapped
   by regalloc, liveness, copy_prop, dce, inline and unroll), is written
   once in the preheader (the wrapper file [<fname>.mcfunction]), and
   every read of the original vreg is rewritten to read the carrier
   directly. The defining instruction disappears from the loop body.

   v1 scope: constants only. A loop-body [IConst (v, k)] is hoisted when
   [v] is non-reserved and [v] has exactly one definition in the whole
   function (preheader included). A single-def vreg holding a constant
   reads [k] at every use reached after its definition, so substituting
   the carrier (which holds [k] from function entry on) is sound — a use
   reached before the definition read an undefined slot anyway.

   Why constants only: a carrier is a GLOBAL scoreboard slot. A constant
   carrier holds the same value no matter which invocation of the loop
   wrote it last, so re-entrancy (a call in the body that reaches this
   function again), tick_guard yields and scheduled continuations are
   all harmless. A carrier holding a param-derived invariant would be
   clobbered by a re-entrant invocation's preheader.

   Carrier names come from a module-global counter (never per function:
   see the strength_reduce [$ref_sr_t*] namespace-collision fix), one
   carrier per distinct constant per function. [const_of_carrier] lets
   the unroller keep resolving a for-helper's constant lo/hi when the
   caller's argument constants were hoisted first (Phase 3 processes
   functions one at a time, so the caller is often already rewritten).

   Placement: the last step of [Optimize.run], after the second M3a
   sweep. Running it earlier would hide constants from const_fold,
   strength reduction's step detection ([i + 1]'s [1]) and the
   unroller's loop shape.

   Only loops headed by the function entry (TCO'd self loops) with at
   least one REACHABLE latch are considered — the unroller leaves a stale
   self-[TTail] in its dead original body block, which must not make an
   unrolled helper look like a loop (see [Cfg.block_is_reachable]).
   Nothing here looks at sizes or positions, so [IMark] cannot influence
   a decision. Toggle: [MCAML_NO_LICM_SCALAR=1]. *)

open Cfg

let disabled = Cfg.pass_disabled "MCAML_NO_LICM_SCALAR"

let global_counter = ref 0

let carrier_values : (vreg, int) Hashtbl.t = Hashtbl.create 16

let const_of_carrier (v : vreg) : int option =
  Hashtbl.find_opt carrier_values v

let mint_carrier (k : int) : vreg =
  let n = !global_counter in
  incr global_counter;
  let c = Printf.sprintf "$ref_licm_%d" n in
  Hashtbl.replace carrier_values c k;
  c

(* Labels of reachable blocks inside an entry-headed loop that has at
   least one reachable latch. *)
let loop_blocks (cfg : cfg_func) : (label, unit) Hashtbl.t =
  let idom = Dominators.compute cfg in
  let loops = Loop_detect.find_loops cfg idom in
  let reach l = block_is_reachable cfg cfg.blocks.(l) in
  let out = Hashtbl.create 16 in
  List.iter (fun (lp : Loop_detect.loop) ->
    if lp.header = cfg.entry
       && List.exists (fun (latch, _) -> reach latch) lp.back_edges
    then
      List.iter (fun l -> if reach l then Hashtbl.replace out l ()) lp.body
  ) loops;
  out

let run (cfg : cfg_func) : bool =
  if disabled || cfg.is_template then false
  else begin
    let in_loop = loop_blocks cfg in
    if Hashtbl.length in_loop = 0 then false
    else begin
      let def_counts : (vreg, int) Hashtbl.t = Hashtbl.create 32 in
      let count i =
        match instr_def i with
        | Some d ->
            Hashtbl.replace def_counts d
              (1 + Option.value ~default:0 (Hashtbl.find_opt def_counts d))
        | None -> ()
      in
      Array.iter (fun (b : block) -> List.iter count b.instrs) cfg.blocks;
      List.iter count cfg.preheader_instrs;
      (* vreg -> carrier, in block/instruction order. *)
      let subst : (vreg, vreg) Hashtbl.t = Hashtbl.create 16 in
      let by_value : (int, vreg) Hashtbl.t = Hashtbl.create 8 in
      let new_pre = ref [] in
      Array.iter (fun (b : block) ->
        if Hashtbl.mem in_loop b.label then
          List.iter (function
            | IConst (v, k)
              when not (is_reserved v)
                   && Hashtbl.find_opt def_counts v = Some 1 ->
                let c =
                  match Hashtbl.find_opt by_value k with
                  | Some c -> c
                  | None ->
                      let c = mint_carrier k in
                      Hashtbl.replace by_value k c;
                      new_pre := IConst (c, k) :: !new_pre;
                      c
                in
                Hashtbl.replace subst v c
            | _ -> ()) b.instrs
      ) cfg.blocks;
      if Hashtbl.length subst = 0 then false
      else begin
        let f v = Option.value ~default:v (Hashtbl.find_opt subst v) in
        Array.iter (fun (b : block) ->
          b.instrs <-
            List.filter_map (fun i ->
              match i with
              | IConst (v, _) when Hashtbl.mem subst v -> None
              | _ -> Some (map_instr_operands ~def:Fun.id ~use:f i))
              b.instrs;
          b.term <- map_term_vregs f b.term;
          b.guards <- List.map (fun (c, p) -> (f c, p)) b.guards
        ) cfg.blocks;
        cfg.preheader_instrs <-
          List.map (map_instr_operands ~def:Fun.id ~use:f)
            cfg.preheader_instrs
          @ List.rev !new_pre;
        true
      end
    end
  end
