(* Unroll invariants:
   - renaming: only vregs DEFINED in the body block get the per-iteration
     $un<k>_ prefix; loop-invariant vregs defined in the header (scalar
     free vars carried via ICopy(k, param_N)) are shared by every clone;
     reserved slots are never renamed;
   - each clone materializes the loop var as IConst($un<k>_<lv>, lo + k);
   - the stale original body (still ending in a self-TTail) is left with
     no preds, so Cfg.block_is_reachable rejects it and no reachable block
     keeps a self-tail; preds stay consistent with the terminators;
   - trip-count constants must be defined BEFORE the call: a post-call
     IConst of the same (possibly reallocated) slot doesn't count. *)

open Cfg
open Cfg_fixtures

let helper_name = "main__for1"

(* Canonical for_lift helper: for i = param_0 to param_1 - 1, with a
   loop-invariant scalar free var [k] (param_2). *)
let helper () =
  mk_func ~fname:helper_name
    [ mk_block 0
        [ ICopy ("i", "param_0"); ICopy ("hi", "param_1");
          ICopy ("k", "param_2"); IBinOp ("c", Ast.Lt, "i", "hi") ]
        (TBranch ("c", 1, 2, 3));
      mk_block 1 ~guards:[ ("c", Pos) ]
        [ IBinOp ("t", Ast.Mult, "i", "k");
          IArrSet ("arr1", "i", "t");
          ICopy ("$ref_last", "t");
          IConst ("one", 1); IBinOp ("i2", Ast.Add, "i", "one") ]
        (TTail (helper_name, [ "i2"; "hi"; "k" ]));
      mk_block 2 ~guards:[ ("c", Neg) ] [ IConst ("$ret", 0) ] (TJump 3);
      mk_block 3 [] TRet ]

let caller ?(late = false) ?(callee = helper_name) () =
  let call = ICall (None, callee, [ "lo"; "hi"; "kk" ]) in
  let body =
    if late then
      (* hi's const is only known after the call (slot reused). *)
      [ IConst ("lo", 0); ICopy ("hi", "param_0"); IConst ("kk", 5); call;
        IConst ("hi", 3) ]
    else [ IConst ("lo", 0); IConst ("hi", 3); IConst ("kk", 5); call ]
  in
  mk_func ~fname:"main" [ mk_block 0 body TRet ]

let check_unrolled () =
  let h = helper () in
  let tbl = table_of [ caller (); h ] in
  Alcotest.(check bool) "unrolled" true (Unroll.run tbl h);
  let reachable =
    List.filter (Cfg.block_is_reachable h) (Array.to_list h.blocks)
  in
  (* Stale body: present, unreachable, still holding its TTail. *)
  let stale = h.blocks.(1) in
  Alcotest.(check bool) "stale body unreachable" false
    (Cfg.block_is_reachable h stale);
  Alcotest.(check bool) "no reachable self-tail" false
    (List.exists (fun b -> match b.term with TTail _ -> true | _ -> false)
       reachable);
  Alcotest.(check bool) "preds consistent with terminators" true
    (preds_consistent h);
  Alcotest.(check bool) "exit guards cleared" true (h.blocks.(2).guards = []);
  (* Three clones, chained header -> c0 -> c1 -> c2 -> exit. *)
  let clones = [ 4; 5; 6 ] in
  Alcotest.(check int) "block count" 7 (Array.length h.blocks);
  Alcotest.(check bool) "header jumps to first clone" true
    (h.blocks.(0).term = TJump 4);
  Alcotest.(check bool) "last clone jumps to exit" true
    (h.blocks.(6).term = TJump 2);
  List.iteri (fun k l ->
    let b = h.blocks.(l) in
    let p = Printf.sprintf "$un%d_" k in
    (match b.instrs with
     | IConst (lv, v) :: _ ->
         Alcotest.(check string) "loop var renamed" (p ^ "i") lv;
         Alcotest.(check int) "loop var value" k v
     | _ -> Alcotest.fail "clone must start with the loop-var IConst");
    let vs = all_vregs { h with blocks = [| b |] } in
    List.iter (fun v ->
      let body_def = List.mem v [ "t"; "one"; "i2"; "i" ] in
      if body_def then
        Alcotest.failf "clone %d: body-defined %s not renamed" k v;
      if String.starts_with ~prefix:"$un" v then
        (if not (String.starts_with ~prefix:p v) then
           Alcotest.failf "clone %d: foreign prefix on %s" k v)
      else if not (List.mem v [ "k"; "$ref_last" ]) then
        Alcotest.failf "clone %d: unexpected unrenamed vreg %s" k v) vs;
    Alcotest.(check bool) "invariant k shared, not renamed" true
      (List.mem "k" vs);
    Alcotest.(check bool) "reserved $ref_ slot kept" true
      (List.mem "$ref_last" vs)) clones

let check_late_const () =
  let h = helper () in
  let tbl = table_of [ caller ~late:true (); h ] in
  Alcotest.(check bool) "post-call const ignored" false (Unroll.run tbl h)

let check_not_synthetic () =
  (* Same canonical shape and constant trip count, but a user name. *)
  let h = { (helper ()) with fname = "user_loop" } in
  h.blocks.(1).term <- TTail ("user_loop", [ "i2"; "hi"; "k" ]);
  let tbl = table_of [ caller ~callee:"user_loop" (); h ] in
  Alcotest.(check bool) "non-__for function never unrolled" false
    (Unroll.run tbl h)

let suite =
  [ ( "unroll",
      [ Alcotest.test_case "renaming + stale body" `Quick check_unrolled;
        Alcotest.test_case "post-call trip const" `Quick check_late_const;
        Alcotest.test_case "only for_lift helpers" `Quick check_not_synthetic ] ) ]
