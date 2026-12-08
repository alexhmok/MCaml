(* Regalloc_cfg.alloc invariants, checked against the pre-allocation
   CFG's own liveness:
   - every vreg maps to exactly one slot, consistently across instrs,
     terminators and guard chains;
   - no two simultaneously-live vregs share a slot (a def interferes with
     everything live after it; every live set is pairwise disjoint);
   - IBinOp's dest never shares a slot with an operand (the emitted
     [d := v1; d op= v2] would clobber v2);
   - reserved vregs ($ret, $arr_result, param_N, $ref_ slots) are
     identity-mapped and never minted into $rN;
   - slot_count equals the number of distinct $rN slots used. *)

open Cfg
open Cfg_fixtures

(* Recover the vreg -> slot map by zipping the pre-alloc copy with the
   rewritten CFG operand-by-operand. Fails on an inconsistent mapping. *)
let slot_map (before : cfg_func) (after : cfg_func) : (vreg, vreg) Hashtbl.t =
  let m = Hashtbl.create 32 in
  let pair v s =
    match Hashtbl.find_opt m v with
    | None -> Hashtbl.replace m v s
    | Some s' ->
        if s <> s' then
          Alcotest.failf "vreg %s mapped to both %s and %s" v s' s
  in
  Array.iteri (fun l (b : block) ->
    let a = after.blocks.(l) in
    List.iter2 (fun i i' ->
      (match instr_def i, instr_def i' with
       | Some d, Some d' -> pair d d'
       | None, None -> ()
       | _ -> Alcotest.fail "def shape changed");
      List.iter2 pair (instr_uses i) (instr_uses i')) b.instrs a.instrs;
    List.iter2 pair (term_uses b.term) (term_uses a.term);
    List.iter2 (fun (v, _) (v', _) -> pair v v') b.guards a.guards
  ) before.blocks;
  m

let check_alloc (f : cfg_func) =
  let before = copy_func f in
  let lv = Liveness.analyze before in
  Regalloc_cfg.alloc f;
  let m = slot_map before f in
  let slot v = Hashtbl.find m v in
  (* Reserved: identity. Others: a minted $rN. *)
  Hashtbl.iter (fun v s ->
    if Cfg.is_reserved v then
      Alcotest.(check string) ("reserved identity " ^ v) v s
    else if not (String.length s > 2 && String.sub s 0 2 = "$r") then
      Alcotest.failf "non-reserved %s got non-slot %s" v s) m;
  let slots =
    Hashtbl.fold (fun v s acc ->
      if Cfg.is_reserved v || List.mem s acc then acc else s :: acc) m []
  in
  Alcotest.(check int) "slot_count = distinct slots" (List.length slots)
    f.slot_count;
  let disjoint what set =
    let vs = Liveness.VSet.elements set in
    List.iter (fun a -> List.iter (fun b ->
      if a < b && slot a = slot b then
        Alcotest.failf "%s: %s and %s both live, share %s" what a b (slot a))
      vs) vs
  in
  Array.iteri (fun l (b : block) ->
    if Cfg.block_is_reachable before b then begin
      let pb = lv.Liveness.per_block.(l) in
      disjoint (Printf.sprintf "L%d live_in" l) pb.Liveness.live_in;
      disjoint (Printf.sprintf "L%d live_out" l) pb.Liveness.live_out;
      List.iteri (fun i ins ->
        let after = lv.Liveness.per_instr.(l).(i) in
        disjoint (Printf.sprintf "L%d after #%d" l i) after;
        match instr_def ins with
        | Some d when not (Cfg.is_reserved d) ->
            Liveness.VSet.iter (fun v ->
              if v <> d && slot v = slot d then
                Alcotest.failf "L%d #%d: def %s clobbers live %s (%s)" l i d
                  v (slot d)) after;
            (match ins with
             | IBinOp (_, _, x, y) ->
                 List.iter (fun u ->
                   if u <> d && not (Cfg.is_reserved u) && slot u = slot d
                   then Alcotest.failf "IBinOp dest %s aliases operand %s" d u)
                   [ x; y ]
             | _ -> ())
        | _ -> ()) b.instrs
    end) before.blocks

(* Branchy function with a non-tail call, guard-pinned cond, reserved
   slots in every role, and values live across the branch. *)
let diamond () =
  mk_func
    [ mk_block 0
        [ ICopy ("a", "param_0"); ICopy ("b", "param_1"); IConst ("k", 3);
          IBinOp ("s", Ast.Add, "a", "b"); IBinOp ("t", Ast.Mult, "s", "k");
          IArrGet ("e", "arr1", "a"); ICopy ("$ref_acc", "e");
          IBinOp ("c", Ast.Lt, "t", "a") ]
        (TBranch ("c", 1, 2, 3));
      mk_block 1 ~guards:[ ("c", Pos) ]
        [ IBinOp ("u", Ast.Sub, "t", "b"); IBinOp ("v", Ast.Add, "u", "u");
          ICopy ("$ret", "v") ]
        (TJump 3);
      mk_block 2 ~guards:[ ("c", Neg) ]
        [ IConst ("w", 7); IBinOp ("x", Ast.Mult, "w", "s");
          ICall (None, "g", [ "x"; "$arr_result" ]); ICopy ("y", "$ret");
          IBinOp ("z", Ast.Add, "y", "a"); ICopy ("$ret", "z") ]
        (TJump 3);
      mk_block 3 [] TRet ]

(* Both operands die at the IBinOp: only the dual-position encoding
   keeps the dest out of their slots. *)
let rbw () =
  mk_func
    [ mk_block 0
        [ IConst ("p", 1); IConst ("q", 2); IBinOp ("r", Ast.Sub, "p", "q");
          IConst ("p2", 5); IBinOp ("r2", Ast.Div, "r", "p2");
          ICopy ("$ret", "r2") ]
        TRet ]

(* TCO'd self-loop: loop-carried values live around the back edge. *)
let loop () =
  mk_func
    [ mk_block 0
        [ ICopy ("i", "param_0"); ICopy ("n", "param_1");
          ICopy ("acc", "param_2"); IBinOp ("c", Ast.Lt, "i", "n") ]
        (TBranch ("c", 1, 2, 3));
      mk_block 1 ~guards:[ ("c", Pos) ]
        [ IArrGet ("x", "arr2", "i"); IBinOp ("acc2", Ast.Add, "acc", "x");
          IConst ("one", 1); IBinOp ("i2", Ast.Add, "i", "one") ]
        (TTail ("f", [ "i2"; "n"; "acc2" ]));
      mk_block 2 ~guards:[ ("c", Neg) ] [ ICopy ("$ret", "acc") ] (TJump 3);
      mk_block 3 [] TRet ]

(* Deterministic random straight-line ANF programs ending in a diamond:
   many overlapping lifetimes. *)
let random_func seed =
  let st = Random.State.make [| seed |] in
  let defined = ref [ "v0"; "v1" ] in
  let fresh = ref 2 in
  let pick () = List.nth !defined (Random.State.int st (List.length !defined)) in
  let ops = [| Ast.Add; Ast.Sub; Ast.Mult; Ast.Lt; Ast.Eq |] in
  let gen n =
    List.init n (fun _ ->
      let d = Printf.sprintf "v%d" !fresh in
      incr fresh;
      let i =
        match Random.State.int st 4 with
        | 0 -> IConst (d, Random.State.int st 9)
        | 1 -> ICopy (d, pick ())
        | _ ->
            IBinOp (d, ops.(Random.State.int st (Array.length ops)), pick (),
                    pick ())
      in
      defined := d :: !defined;
      i)
  in
  let pre = [ ICopy ("v0", "param_0"); ICopy ("v1", "param_1") ] @ gen 12 in
  let c = pick () in
  let shared = !defined in
  let arm () =
    defined := shared;
    let body = gen 6 in
    body @ [ ICopy ("$ret", pick ()) ]
  in
  let t = arm () in
  let e = arm () in
  mk_func
    [ mk_block 0 pre (TBranch (c, 1, 2, 3));
      mk_block 1 ~guards:[ (c, Pos) ] t (TJump 3);
      mk_block 2 ~guards:[ (c, Neg) ] e (TJump 3);
      mk_block 3 [] TRet ]

let check_fixture f () = check_alloc (f ())

let check_random () =
  for seed = 1 to 300 do
    check_alloc (random_func seed)
  done

let suite =
  [ ( "regalloc",
      [ Alcotest.test_case "diamond: interference/reserved" `Quick
          (check_fixture diamond);
        Alcotest.test_case "IBinOp read-before-write" `Quick
          (check_fixture rbw);
        Alcotest.test_case "self-loop" `Quick (check_fixture loop);
        Alcotest.test_case "random diamonds (300 seeds)" `Quick check_random ] ) ]
