(* ref_fold.ml — block-local forwarding and dead-store elimination for
   [$ref_*] slots (optimizer plan P2 companion).

   M3a treats every reserved vreg as opaque: a ref is a global
   scoreboard slot that any call may write, so const_fold never learns
   its value and copy_prop never forwards through it. Inside one block,
   between two "barriers" (any instruction that may run other code —
   calls, closure applies, raw commands, region brackets, heap/object
   ops), nothing but the block's own instructions can touch a ref, so:

     - forwarding: after [IConst ($ref_x, k)] / [ICopy ($ref_x, v)]
       (v a non-reserved vreg not redefined since), later reads of
       [$ref_x] in the block read [k] / [v] instead;
     - dead stores: a write to [$ref_x] followed, in the same block and
       with no barrier in between, by another write to [$ref_x] and no
       read of it, is deleted.

   The last write before a barrier or the end of the block always
   stays, so every ref still holds its value wherever other code can
   observe it. This is what lets the P2 dot chain (test_full_chain)
   fold to [$ret = 70]: after inlining and SROA the accumulator ref is
   the only thing left between the constants.

   Runs only in [Optimize.finish] (the P2 driver path), so
   [MCAML_NO_INLINE2=1] also turns it off; [MCAML_NO_REF_FOLD=1] turns
   off just this pass. IMark is neither a barrier nor a use. *)

open Cfg

let disabled = Cfg.pass_disabled "MCAML_NO_REF_FOLD"

let is_ref v = String.starts_with ~prefix:"$ref_" v

(* Instructions that cannot run other code or write a ref except
   through their own destination. *)
let transparent = function
  | IConst _ | ICopy _ | IBinOp _ | IMark _
  | IArrLitConst _ | IArrLitDyn _ | IArrGetStatic _ | IArrGet _
  | IArrSetStatic _ | IArrSet _ -> true
  | _ -> false

type known = KConst of int | KVar of vreg

(* Forwarding. Returns true if anything changed. *)
let forward_block (b : block) : bool =
  let changed = ref false in
  let tbl : (vreg, known) Hashtbl.t = Hashtbl.create 8 in
  (* Block-local constants of ordinary vregs (const_fold's view), so a
     ref-destination copy/binop over constants becomes an IConst —
     const_fold leaves reserved destinations alone. *)
  let consts : (vreg, int) Hashtbl.t = Hashtbl.create 8 in
  let const_of v =
    if is_ref v then
      (match Hashtbl.find_opt tbl v with Some (KConst k) -> Some k | _ -> None)
    else if is_reserved v then None
    else Hashtbl.find_opt consts v
  in
  let out =
    List.map (fun i ->
      if not (transparent i) then begin
        Hashtbl.reset tbl;
        (match instr_def i with
         | Some d -> Hashtbl.remove consts d
         | None -> ());
        i
      end else begin
        (* Rewrite ref reads. A plain ref-to-vreg copy becomes an
           IConst/ICopy; any other read operand is substituted by the
           forwarded vreg (a forwarded constant only applies to the
           whole-copy form, since operands must be vregs). *)
        let i' =
          match i with
          | ICopy (d, v) when is_ref d && const_of v <> None ->
              IConst (d, Option.get (const_of v))
          | IBinOp (d, op, a, b) when is_ref d ->
              (match const_of a, const_of b with
               | Some ka, Some kb ->
                   (match Const_fold.eval_binop op ka kb with
                    | Some k -> IConst (d, k)
                    | None -> i)
               | _ -> i)
          | ICopy (d, s) when is_ref s && not (is_ref d) ->
              (match Hashtbl.find_opt tbl s with
               | Some (KConst k) -> IConst (d, k)
               | Some (KVar v) -> ICopy (d, v)
               | None -> i)
          | _ ->
              map_instr_operands ~def:Fun.id
                ~use:(fun u ->
                  if is_ref u then
                    match Hashtbl.find_opt tbl u with
                    | Some (KVar v) -> v
                    | _ -> u
                  else u) i
        in
        if i' <> i then changed := true;
        (* Update knowledge from the definition. *)
        (match instr_def i' with
         | Some d ->
             Hashtbl.remove consts d;
             (match i' with
              | IConst (_, k) when not (is_reserved d) ->
                  Hashtbl.replace consts d k
              (* local_cse canonicalizes a repeated constant into a copy
                 of its first holder, so follow copies too. *)
              | ICopy (_, v) when not (is_reserved d) ->
                  (match const_of v with
                   | Some k -> Hashtbl.replace consts d k
                   | None -> ())
              | _ -> ());
             (* Anything forwarded from [d] is stale now. *)
             let stale =
               Hashtbl.fold (fun r k acc ->
                 match k with KVar v when v = d -> r :: acc | _ -> acc)
                 tbl [] in
             List.iter (Hashtbl.remove tbl) stale;
             if is_ref d then begin
               Hashtbl.remove tbl d;
               match i' with
               | IConst (_, k) -> Hashtbl.replace tbl d (KConst k)
               | ICopy (_, v) when not (is_reserved v) ->
                   Hashtbl.replace tbl d (KVar v)
               | _ -> ()
             end
         | None -> ());
        i'
      end) b.instrs
  in
  b.instrs <- out;
  !changed

(* Dead-store elimination, backward walk. [pending] = refs that will be
   overwritten later in the block before any read or barrier. *)
let dse_block (b : block) (term_uses : vreg list) : bool =
  let changed = ref false in
  let pending : (vreg, unit) Hashtbl.t = Hashtbl.create 8 in
  ignore term_uses;
  let rev = List.rev b.instrs in
  let kept =
    List.fold_left (fun acc i ->
      if not (transparent i) then begin
        Hashtbl.reset pending; i :: acc
      end else
        match instr_def i with
        | Some d when is_ref d && Hashtbl.mem pending d
                      && not (List.mem d (instr_uses i)) ->
            changed := true; acc
        | _ ->
            (match instr_def i with
             | Some d when is_ref d -> Hashtbl.replace pending d ()
             | _ -> ());
            List.iter (fun u -> if is_ref u then Hashtbl.remove pending u)
              (instr_uses i);
            i :: acc) [] rev
  in
  b.instrs <- kept;
  !changed

let run (cfg : cfg_func) : bool =
  if disabled || cfg.is_template then false
  else
    Array.fold_left (fun acc (b : block) ->
      if block_is_reachable cfg b then
        (* Guard conds are read by every instruction of the block; a
           ref used as a guard cond is never forwarded or dropped. *)
        if List.exists (fun (c, _) -> is_ref c) b.guards then acc
        else
          let c1 = forward_block b in
          let c2 = dse_block b (term_uses b.term) in
          c1 || c2 || acc
      else acc) false cfg.blocks
