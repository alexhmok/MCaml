(* Closure specialization invariants:
   - same function: an IApply whose closure resolves (single def, through
     single-def ICopy chains) to an IClosureMake becomes a direct ICall to
     the lambda helper with captures prepended;
   - unresolvable closures stay IApply: a merge (two defs), or a closure
     read back out of a $ref_ slot (writable by name from other functions);
   - cross function: a known closure passed to a HOF that only applies its
     TFun param gets a clone keyed by the lambda; the clone's param slot is
     dropped, captures become trailing params, and the call site follows.
     A HOF that forwards the closure (to another call) is not cloned;
   - a TFun-param function left with no caller is retired (is_template). *)

open Cfg
open Cfg_fixtures

let tfun = Ast.TFun ([ Ast.TInt ], Ast.TInt)

let applies f = List.exists (function IApply _ -> true | _ -> false) (all_instrs f)

let check_same_function () =
  let f =
    mk_func ~fname:"main"
      [ mk_block 0
          [ IConst ("a", 2); IConst ("x", 5);
            IClosureMake ("cl", "main__lam1", [ "a" ]); ICopy ("cl2", "cl");
            IApply (Some "r", "cl2", [ "x" ]); ICopy ("$ret", "r") ]
          TRet ]
  in
  Closure_spec.run (table_of [ f ]);
  Alcotest.(check bool) "direct call with captures first" true
    (List.mem (ICall (Some "r", "main__lam1", [ "a"; "x" ])) (all_instrs f));
  Alcotest.(check bool) "no IApply left" false (applies f)

let check_unresolvable () =
  let merge =
    mk_func ~fname:"m"
      [ mk_block 0 [ IConst ("c", 1); IConst ("x", 1) ] (TBranch ("c", 1, 2, 3));
        mk_block 1 ~guards:[ ("c", Pos) ]
          [ IClosureMake ("cl", "m__lam1", []) ] (TJump 3);
        mk_block 2 ~guards:[ ("c", Neg) ]
          [ IClosureMake ("cl", "m__lam2", []) ] (TJump 3);
        mk_block 3 [ IApply (Some "$ret", "cl", [ "x" ]) ] TRet ]
  in
  let via_ref =
    mk_func ~fname:"r"
      [ mk_block 0
          [ IConst ("x", 1); IClosureMake ("cl", "r__lam1", []);
            ICopy ("$ref_h", "cl"); ICopy ("k", "$ref_h");
            IApply (Some "$ret", "k", [ "x" ]) ]
          TRet ]
  in
  let into_ref =
    (* Even a single in-function IClosureMake straight into a $ref_ slot
       proves nothing: for_lift helpers may overwrite the slot by name. *)
    mk_func ~fname:"q"
      [ mk_block 0
          [ IConst ("x", 1); IClosureMake ("$ref_g", "q__lam1", []);
            IApply (Some "$ret", "$ref_g", [ "x" ]) ]
          TRet ]
  in
  Closure_spec.run (table_of [ merge; via_ref; into_ref ]);
  Alcotest.(check bool) "merged closure stays IApply" true (applies merge);
  Alcotest.(check bool) "ref-held closure stays IApply" true (applies via_ref);
  Alcotest.(check bool) "closure built into a ref stays IApply" true
    (applies into_ref)

let hof ?(forward = false) () =
  mk_func ~fname:"hof" ~params:[ ("f", tfun); ("y", Ast.TInt) ]
    [ mk_block 0
        ([ ICopy ("fv", "param_0"); ICopy ("yv", "param_1") ]
         @ (if forward then [ ICall (None, "sink", [ "fv" ]) ] else [])
         @ [ IApply (Some "r", "fv", [ "yv" ]); ICopy ("$ret", "r") ])
        TRet ]

let caller () =
  mk_func ~fname:"main"
    [ mk_block 0
        [ IConst ("a", 3); IConst ("y", 4);
          IClosureMake ("cl", "main__lam1", [ "a" ]);
          ICall (None, "hof", [ "cl"; "y" ]) ]
        TRet ]

let check_cross_function () =
  let h = hof () and c = caller () in
  let tbl = table_of [ h; c ] in
  Closure_spec.run tbl;
  let clone_name = "hof__clo0_main__lam1" in
  let clone =
    match Hashtbl.find_opt tbl clone_name with
    | Some f -> f
    | None -> Alcotest.fail "no clone keyed by the lambda"
  in
  Alcotest.(check bool) "call site retargeted, closure arg dropped, caps appended"
    true
    (List.mem (ICall (None, clone_name, [ "y"; "a" ])) (all_instrs c));
  Alcotest.(check bool) "clone params: y then capture" true
    (List.map snd clone.params = [ Ast.TInt; Ast.TInt ]);
  Alcotest.(check bool) "clone copies the capture out of param_1 at entry"
    true
    (List.mem (ICopy ("$cap_param_1", "param_1")) (all_instrs clone));
  Alcotest.(check bool) "clone calls the lambda directly" true
    (List.mem (ICall (Some "r", "main__lam1", [ "$cap_param_1"; "yv" ]))
       (all_instrs clone));
  Alcotest.(check bool) "clone has no IApply" false (applies clone);
  Alcotest.(check bool) "clone reads y from renumbered param_0" true
    (List.mem (ICopy ("yv", "param_0")) (all_instrs clone));
  Alcotest.(check bool) "original HOF untouched" true (applies h);
  Alcotest.(check bool) "orphaned HOF retired" true h.is_template

let check_forwarding_blocks () =
  let h = hof ~forward:true () and c = caller () in
  let tbl = table_of [ h; c ] in
  Closure_spec.run tbl;
  Alcotest.(check bool) "no clone" false
    (Hashtbl.mem tbl "hof__clo0_main__lam1");
  Alcotest.(check bool) "call site untouched" true
    (List.mem (ICall (None, "hof", [ "cl"; "y" ])) (all_instrs c));
  Alcotest.(check bool) "still-called HOF not retired" false h.is_template

let suite =
  [ ( "closure_spec",
      [ Alcotest.test_case "same-function resolve" `Quick check_same_function;
        Alcotest.test_case "merge / ref stay IApply" `Quick check_unresolvable;
        Alcotest.test_case "cross-function clone" `Quick check_cross_function;
        Alcotest.test_case "forwarded closure not cloned" `Quick
          check_forwarding_blocks ] ) ]
