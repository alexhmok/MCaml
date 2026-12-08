(* M3a local passes: copy_prop, local_cse, dce.

   DCE:        drops dead pure defs (IConst/ICopy/IBinOp/IClosureMake) but
               never a side-effecting instruction, even when its def is
               dead; never a write to a reserved slot; keeps a def whose
               only reader is a successor block's guard chain.
   local_cse:  merges equal pure expressions (commutatively), never across
               a redefinition of an operand, and never touches stores — two
               writes to the same (aid, k) both survive.
   copy_prop:  substitutes uses only; never rewrites a def through the
               map; forgets a fact when either side is redefined; never
               propagates a reserved source (e.g. $ret, clobbered by calls). *)

open Cfg
open Cfg_fixtures

let instrs_t = Alcotest.testable
    (fun fmt l ->
      Format.pp_print_string fmt
        (String.concat "; " (List.map Cfg.string_of_instr l)))
    ( = )

let one_block ?(term = TRet) instrs = mk_func [ mk_block 0 instrs term ]

(* ---- DCE ---- *)

let check_dce_keeps_effects () =
  (* Every def below is dead (nothing reads the x_ defs); only the effects remain. *)
  let effects =
    [ IConst ("i", 0); IConst ("v", 9);
      ICommand "say hi";
      IMark { Srcloc.file = "t.mcaml"; line = 1; col = 1 };
      IArrSetStatic ("arr1", 0, "v");
      IArrSet ("arr1", "i", "v");
      IArrGetStatic ("x1", "arr1", 0);
      IArrGet ("x2", "arr1", "i");
      ICall (Some "x3", "g", [ "v" ]);
      ICall (None, "g", []);
      IApply (Some "x4", "v", [ "i" ]);
      IHeapSet (PoolScratch, "i", "i", "v") ]
  in
  let pure =
    [ IConst ("d1", 1); ICopy ("d2", "v"); IBinOp ("d3", Ast.Add, "v", "v");
      IClosureMake ("d4", "f__lam1", [ "v" ]) ]
  in
  let reserved = [ ICopy ("$ret", "v"); IConst ("$ref_r", 3) ] in
  let f = one_block (effects @ pure @ reserved) in
  ignore (Dce.run f);
  Alcotest.check instrs_t "effects and reserved writes kept, pure dead defs dropped"
    (effects @ reserved) f.blocks.(0).instrs

let check_dce_self_copy () =
  let f = one_block [ IConst ("a", 1); ICopy ("a", "a"); ICopy ("$ret", "a") ] in
  ignore (Dce.run f);
  Alcotest.check instrs_t "self-copy dropped"
    [ IConst ("a", 1); ICopy ("$ret", "a") ] f.blocks.(0).instrs

let check_dce_guard_use () =
  (* c's only reader is the guard chain of blocks 1/2 (the branch is
     the def's last syntactic use, but guards pin it into the arms). *)
  let f =
    mk_func
      [ mk_block 0 [ IConst ("c", 1); IConst ("dead", 4) ]
          (TBranch ("c", 1, 2, 3));
        mk_block 1 ~guards:[ ("c", Pos) ] [ IConst ("$ret", 1) ] (TJump 3);
        mk_block 2 ~guards:[ ("c", Neg) ] [ IConst ("$ret", 2) ] (TJump 3);
        mk_block 3 [] TRet ]
  in
  ignore (Dce.run f);
  Alcotest.check instrs_t "cond kept, dead const dropped" [ IConst ("c", 1) ]
    f.blocks.(0).instrs

(* ---- local_cse ---- *)

let run_cse instrs =
  let f = one_block instrs in
  ignore (Local_cse.run f);
  f.blocks.(0).instrs

let check_cse_stores () =
  let prog =
    [ IConst ("x", 1); IConst ("y", 2); IConst ("k", 0);
      IArrSetStatic ("arr1", 0, "x");
      IArrSetStatic ("arr1", 0, "y");
      IArrSet ("arr1", "k", "x");
      IArrSet ("arr1", "k", "x");
      IArrGetStatic ("g1", "arr1", 0);
      IArrSetStatic ("arr1", 0, "x");
      IArrGetStatic ("g2", "arr1", 0) ]
  in
  Alcotest.check instrs_t "stores and loads untouched" prog (run_cse prog)

let check_cse_merges () =
  let out =
    run_cse
      [ ICopy ("a", "param_0"); ICopy ("b", "param_1");
        IBinOp ("s1", Ast.Add, "a", "b"); IBinOp ("s2", Ast.Add, "b", "a");
        IBinOp ("d1", Ast.Sub, "a", "b"); IBinOp ("d2", Ast.Sub, "b", "a");
        IConst ("k1", 5); IConst ("k2", 5) ]
  in
  Alcotest.check instrs_t "commutative add merged, sub not"
    [ ICopy ("a", "param_0"); ICopy ("b", "param_1");
      IBinOp ("s1", Ast.Add, "a", "b"); ICopy ("s2", "s1");
      IBinOp ("d1", Ast.Sub, "a", "b"); IBinOp ("d2", Ast.Sub, "b", "a");
      IConst ("k1", 5); ICopy ("k2", "k1") ]
    out

let check_cse_kill () =
  (* Redefining an operand (a) or the holder (s1) invalidates the
     expression; a later identical BinOp must be recomputed. *)
  let prog =
    [ ICopy ("a", "param_0"); ICopy ("b", "param_1");
      IBinOp ("s1", Ast.Add, "a", "b");
      IConst ("a", 9);
      IBinOp ("s2", Ast.Add, "a", "b");
      IConst ("k1", 3); IConst ("k1", 4); IConst ("k2", 3) ]
  in
  Alcotest.check instrs_t "no merge across redefinition" prog (run_cse prog)

let check_cse_reserved () =
  let prog =
    [ IConst ("$ret", 1); IConst ("x", 1); IConst ("$ref_q", 2);
      IConst ("$ref_q2", 2) ]
  in
  let out = run_cse prog in
  Alcotest.check instrs_t "reserved neither source nor dest" prog out

(* ---- copy_prop ---- *)

let run_cp ?term instrs =
  let f = one_block ?term instrs in
  ignore (Copy_prop.run f);
  f.blocks.(0)

let check_cp_basic () =
  let b =
    run_cp ~term:(TTail ("f", [ "c" ]))
      [ IConst ("a", 1); ICopy ("b", "a"); ICopy ("c", "b");
        IBinOp ("d", Ast.Add, "c", "b") ]
  in
  Alcotest.check instrs_t "uses chased to the root"
    [ IConst ("a", 1); ICopy ("b", "a"); ICopy ("c", "a");
      IBinOp ("d", Ast.Add, "a", "a") ]
    b.instrs;
  Alcotest.(check bool) "terminator use rewritten" true
    (b.term = TTail ("f", [ "a" ]))

let check_cp_kill () =
  let b =
    run_cp
      [ IConst ("a", 1); ICopy ("x", "a");
        IConst ("a", 2);                      (* source redefined *)
        IBinOp ("u", Ast.Add, "x", "x");      (* must still read x *)
        ICopy ("y", "u");
        IConst ("y", 7);                      (* dest redefined: def kept *)
        IBinOp ("w", Ast.Add, "y", "y") ]
  in
  Alcotest.check instrs_t "facts killed on redefinition"
    [ IConst ("a", 1); ICopy ("x", "a"); IConst ("a", 2);
      IBinOp ("u", Ast.Add, "x", "x"); ICopy ("y", "u"); IConst ("y", 7);
      IBinOp ("w", Ast.Add, "y", "y") ]
    b.instrs

let check_cp_reserved () =
  let prog =
    [ ICall (None, "g", []); ICopy ("r", "$ret");
      ICall (None, "h", []); IBinOp ("s", Ast.Add, "r", "r");
      ICopy ("p", "param_0"); ICopy ("$ret", "s");
      IBinOp ("t", Ast.Add, "p", "p") ]
  in
  let b = run_cp prog in
  Alcotest.check instrs_t "reserved sources never propagated" prog b.instrs

let suite =
  [ ( "dce",
      [ Alcotest.test_case "keeps side effects + reserved writes" `Quick
          check_dce_keeps_effects;
        Alcotest.test_case "drops self-copy" `Quick check_dce_self_copy;
        Alcotest.test_case "guard-only use keeps def" `Quick check_dce_guard_use ] );
    ( "local_cse",
      [ Alcotest.test_case "never merges stores/loads" `Quick check_cse_stores;
        Alcotest.test_case "merges pure exprs" `Quick check_cse_merges;
        Alcotest.test_case "kill on redefinition" `Quick check_cse_kill;
        Alcotest.test_case "reserved untouched" `Quick check_cse_reserved ] );
    ( "copy_prop",
      [ Alcotest.test_case "substitutes uses" `Quick check_cp_basic;
        Alcotest.test_case "kill on redefinition" `Quick check_cp_kill;
        Alcotest.test_case "reserved sources" `Quick check_cp_reserved ] ) ]
