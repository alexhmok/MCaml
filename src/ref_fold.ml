(* ref_fold.ml — block-local constant forwarding for [$ref_*] slots
   (optimizer plan P2 companion).

   M3a treats every reserved vreg as opaque: a ref is a global
   scoreboard slot that any call may write, so const_fold never learns
   its value and copy_prop never forwards through it. Inside one block,
   between two "barriers" (any instruction that may run other code —
   calls, closure applies, raw commands, region brackets, heap/object
   ops), nothing but the block's own instructions can touch a ref, so
   after a ref is written with a value known at compile time
   ([IConst ($ref_x, k)], or a ref-destination copy/binop whose operands
   are block-local constants, which this pass first turns into such an
   IConst), a later read [ICopy (d, $ref_x)] in the block becomes
   [IConst (d, k)].

   Only CONSTANTS are forwarded, and no ref write is ever deleted:
   tick_split may later cut the block into [__cont] files run on later
   ticks, and between ticks other functions reuse the [$rN] slots. A
   rematerialized constant is safe across such a cut; forwarding a ref
   read to the vreg it was copied from (or dropping a ref write as
   dead) would leave the value living only in a [$rN] slot, or the ref
   stale, across the cut — breaking the documented guarantee that refs
   carry values across tick boundaries.

   This is what lets the P2 dot chain (test_full_chain) fold to
   [$ret = 70]: after inlining and SROA the accumulator ref is the only
   thing left between the constants.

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

type known = KConst of int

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
               | None -> i)
          | _ -> i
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
             if is_ref d then begin
               Hashtbl.remove tbl d;
               match i' with
               | IConst (_, k) -> Hashtbl.replace tbl d (KConst k)
               | _ -> ()
             end
         | None -> ());
        i'
      end) b.instrs
  in
  b.instrs <- out;
  !changed

let run (cfg : cfg_func) : bool =
  if disabled || cfg.is_template then false
  else
    Array.fold_left (fun acc (b : block) ->
      if block_is_reachable cfg b then
        (* Guard conds are read by every instruction of the block; a
           block guarded by a ref is left alone. *)
        if List.exists (fun (c, _) -> is_ref c) b.guards then acc
        else
          forward_block b || acc
      else acc) false cfg.blocks
