(* Cell_share: which field reads may use the one copy of their cell. *)
open Cfg
open Cfg_fixtures

let form =
  Alcotest.testable (fun ppf f ->
    Format.pp_print_string ppf
      (match f with
       | Cell_share.Single -> "single"
       | Copy -> "copy"
       | Shared -> "shared")) ( = )

let check name f wants =
  let got = Cell_share.analyze f in
  List.iter (fun (site, want) ->
    Alcotest.check form
      (Printf.sprintf "%s: block %d, instr %d" name (fst site) (snd site))
      want (got site)) wants

let line name instrs wants =
  check name (mk_func [ mk_block 0 instrs TRet ])
    (List.mapi (fun i w -> ((0, i), w)) wants)

open Cell_share

let straight () =
  line "head and tail" [ IHead ("a", "c"); ITail ("b", "c") ] [ Copy; Shared ];
  line "one read" [ IHead ("a", "c") ] [ Single ];
  line "two cells" [ IHead ("a", "c"); IHead ("b", "d") ] [ Single; Single ];
  line "the copy is replaced"
    [ IHead ("a", "c"); IHead ("b", "d"); ITail ("e", "c") ]
    [ Single; Single; Single ];
  line "tag and fields"
    [ ITagGet ("t", "c"); IFieldGet ("a", "c", 0); IFieldGet ("b", "c", 1) ]
    [ Copy; Shared; Shared ]

let slots () =
  line "index slot overwritten by the read"
    [ IHead ("c", "c"); ITail ("b", "c") ] [ Single; Single ];
  line "index slot overwritten between"
    [ IHead ("a", "c"); IConst ("c", 3); ITail ("b", "c") ]
    [ Single; Single; Single ];
  line "a copy of the index"
    [ ICopy ("d", "c"); IHead ("c", "d"); ITail ("b", "d") ]
    [ Single; Copy; Shared ];
  line "a copy made after the read"
    [ IHead ("a", "c"); ICopy ("d", "c"); IConst ("c", 3); ITail ("b", "d") ]
    [ Copy; Single; Single; Shared ];
  line "a slot that stops being a copy"
    [ IHead ("a", "c"); ICopy ("c", "x"); ITail ("b", "c") ]
    [ Single; Single; Single ]

let barriers () =
  let lost name i =
    line name [ IHead ("a", "c"); i; ITail ("b", "c") ]
      [ Single; Single; Single ] in
  lost "call" (ICall (None, "g", []));
  lost "apply" (IApply (None, "k", []));
  lost "cmd!" (ICommand "say x");
  lost "region exit" (IRegionExit (0, None, Ast.TInt));
  let kept name i =
    line name [ IHead ("a", "c"); i; ITail ("b", "c") ]
      [ Copy; Single; Shared ] in
  kept "allocation" (ICons ("d", "a", "a"));
  kept "arithmetic" (IBinOp ("d", Ast.Add, "a", "a"))

let diamond ~then_ ~else_ ~join =
  mk_func
    [ mk_block 0 [ ITagGet ("t", "c") ]
        (TBranch ("t", 1, 2, 3));
      mk_block 1 then_ (TJump 3);
      mk_block 2 else_ (TJump 3);
      mk_block 3 join TRet ]

let branches () =
  check "tag, then a field in each arm"
    (diamond ~then_:[ IFieldGet ("a", "c", 0) ]
       ~else_:[ IFieldGet ("a", "c", 1) ] ~join:[ IFieldGet ("b", "c", 2) ])
    [ ((0, 0), Copy); ((1, 0), Shared); ((2, 0), Shared); ((3, 0), Shared) ];
  check "one arm loses the copy"
    (diamond ~then_:[ ICall (None, "g", []) ] ~else_:[]
       ~join:[ IFieldGet ("b", "c", 0) ])
    [ ((0, 0), Single); ((3, 0), Single) ];
  check "one arm copies again"
    (diamond ~then_:[ ICall (None, "g", []); IFieldGet ("a", "c", 0) ]
       ~else_:[] ~join:[ IFieldGet ("b", "c", 0) ])
    [ ((0, 0), Copy); ((1, 1), Copy); ((3, 0), Shared) ];
  check "one arm copies another cell"
    (diamond ~then_:[ IHead ("a", "d") ] ~else_:[]
       ~join:[ IFieldGet ("b", "c", 0) ])
    [ ((0, 0), Single); ((1, 0), Single); ((3, 0), Single) ]

(* A loop: the first read of a round is only covered if the last round
   ended with the same cell, which entry from outside never does. *)
let loops () =
  let f =
    mk_func ~params:[ ("p", Ast.TInt) ]
      [ mk_block 0 [ IHead ("a", "c"); ITail ("b", "c") ]
          (TTail ("f", [ "b" ])) ] in
  check "self loop" f [ ((0, 0), Copy); ((0, 1), Shared) ];
  let f =
    mk_func
      [ mk_block 0 [ IHead ("a", "c") ] (TJump 1);
        mk_block 1 [ ITail ("b", "c"); IConst ("c", 1) ]
          (TBranch ("b", 1, 2, 2));
        mk_block 2 [] TRet ] in
  check "index changes round the loop" f
    [ ((0, 0), Single); ((1, 0), Single) ]

let suite =
  [ ("cell sharing",
     [ Alcotest.test_case "straight line" `Quick straight;
       Alcotest.test_case "slots" `Quick slots;
       Alcotest.test_case "barriers" `Quick barriers;
       Alcotest.test_case "branches" `Quick branches;
       Alcotest.test_case "loops" `Quick loops ]) ]
