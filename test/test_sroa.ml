(* SROA invariants:
   - a local, static-only, single-init array is promoted: no storage op on
     its aid survives, and every read/write becomes a copy of <aid>_<k>;
   - cross-function escape gate: an aid that any OTHER non-template
     function mentions (shared storage path) is never promoted, while a
     template mentioning it does not block promotion;
   - any dynamic access, a second init, or no static use blocks it. *)

open Cfg
open Cfg_fixtures

let touches aid = function
  | IArrLitConst (a, _) | IArrLitDyn (a, _) | IArrGetStatic (_, a, _)
  | IArrGet (_, a, _) | IArrSetStatic (a, _, _) | IArrSet (a, _, _) ->
      a = aid
  | _ -> false

let owner ?(extra = []) () =
  mk_func ~fname:"main"
    [ mk_block 0
        ([ IArrLitConst ("arr1", [ 10; 20; 30 ]);
           IArrGetStatic ("x", "arr1", 1);
           IConst ("v", 7);
           IArrSetStatic ("arr1", 2, "v");
           IArrGetStatic ("y", "arr1", 2);
           IBinOp ("s", Ast.Add, "x", "y");
           ICopy ("$ret", "s") ]
         @ extra)
        TRet ]

let other ?(template = false) () =
  { (mk_func ~fname:"main__for1"
       [ mk_block 0 [ IArrGetStatic ("z", "arr1", 0); ICopy ("$ret", "z") ]
           TRet ])
    with is_template = template }

let check_promoted () =
  let f = owner () in
  let tbl = table_of [ f; other ~template:true () ] in
  Alcotest.(check bool) "promoted" true (Sroa.run ~fn_table:tbl f);
  Alcotest.(check bool) "no storage op on arr1 survives" false
    (List.exists (touches "arr1") (all_instrs f));
  Alcotest.(check bool) "element writes/reads become slot copies" true
    (all_instrs f
     = [ IConst ("arr1_0", 10); IConst ("arr1_1", 20); IConst ("arr1_2", 30);
         ICopy ("x", "arr1_1"); IConst ("v", 7); ICopy ("arr1_2", "v");
         ICopy ("y", "arr1_2"); IBinOp ("s", Ast.Add, "x", "y");
         ICopy ("$ret", "s") ])

let unchanged name ?fn_table f =
  let before = all_instrs f in
  Alcotest.(check bool) (name ^ ": not promoted") false
    (Sroa.run ?fn_table f);
  Alcotest.(check bool) (name ^ ": untouched") true (all_instrs f = before)

let check_escape_gate () =
  let f = owner () in
  unchanged "shared with sibling" ~fn_table:(table_of [ f; other () ]) f

let check_blockers () =
  unchanged "dynamic get"
    (owner ~extra:[ IConst ("i", 0); IArrGet ("q", "arr1", "i") ] ());
  unchanged "dynamic set"
    (owner ~extra:[ IConst ("i", 0); IArrSet ("arr1", "i", "i") ] ());
  unchanged "second init" (owner ~extra:[ IArrLitConst ("arr1", [ 1; 2; 3 ]) ] ());
  unchanged "out of range" (owner ~extra:[ IArrGetStatic ("q", "arr1", 3) ] ());
  unchanged "no static use"
    (mk_func ~fname:"main" [ mk_block 0 [ IArrLitConst ("arr1", [ 1 ]) ] TRet ]);
  unchanged "pseudo-arr escape"
    (owner ~extra:[ ICall (None, "g", [ "#arr:arr1" ]) ] ())

let suite =
  [ ( "sroa",
      [ Alcotest.test_case "local static array promoted" `Quick check_promoted;
        Alcotest.test_case "cross-function escape gate" `Quick check_escape_gate;
        Alcotest.test_case "blockers" `Quick check_blockers ] ) ]
