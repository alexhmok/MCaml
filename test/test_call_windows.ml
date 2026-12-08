(* Call_windows (3b): bases follow the call graph (callees below
   callers, SCCs share one base), slots are renamed into the window, and
   [clobbers] is the union of every reachable function's window. *)

open Cfg
open Cfg_fixtures

(* g: leaf, 2 slots. f: calls g with $r0 live across, 3 slots.
   r: self-recursive (non-tail) and calls g, 2 slots. *)
let table () =
  let t = Hashtbl.create 4 in
  Hashtbl.replace t "g" (mk_func ~fname:"g" ~slot_count:2
    [ mk_block 0 [ ICopy ("$r0", "param_0"); IConst ("$r1", 1);
                   IBinOp ("$ret", Ast.Add, "$r0", "$r1") ] TRet ]);
  Hashtbl.replace t "f" (mk_func ~fname:"f" ~slot_count:3
    [ mk_block 0 [ ICopy ("$r0", "param_0");
                   ICall (Some "$r1", "g", [ "$r0" ]);
                   IBinOp ("$r2", Ast.Add, "$r0", "$r1");
                   ICopy ("$ret", "$r2") ] TRet ]);
  Hashtbl.replace t "r" (mk_func ~fname:"r" ~slot_count:2
    [ mk_block 0 [ ICopy ("$r0", "param_0");
                   ICall (Some "$r1", "r", [ "$r0" ]);
                   ICall (Some "$r1", "g", [ "$r1" ]);
                   ICopy ("$ret", "$r1") ] TRet ]);
  t

let uses_of (cfg : cfg_func) =
  List.concat_map (fun i -> instr_uses i @ Option.to_list (instr_def i))
    cfg.blocks.(0).instrs
  |> List.filter (fun v -> v <> "$ret" && String.length v > 2 && String.sub v 0 2 = "$r")
  |> List.sort_uniq compare

let check_windows () =
  let t = table () in
  let w = Call_windows.run t Closure_layout.empty [ "g"; "f"; "r" ] in
  Alcotest.(check (list string)) "g keeps the bottom window" [ "$r0"; "$r1" ]
    (uses_of (Hashtbl.find t "g"));
  Alcotest.(check (list string)) "f sits above g" [ "$r2"; "$r3"; "$r4" ]
    (uses_of (Hashtbl.find t "f"));
  Alcotest.(check (list string)) "r sits above g" [ "$r2"; "$r3" ]
    (uses_of (Hashtbl.find t "r"));
  let c = w.Call_windows.clobbers in
  Alcotest.(check bool) "g writes $r1" true (c (Some "g") "$r1");
  Alcotest.(check bool) "g never writes f's $r2" false (c (Some "g") "$r2");
  Alcotest.(check bool) "r (recursive) writes its own $r2" true (c (Some "r") "$r2");
  Alcotest.(check bool) "r reaches g's $r0" true (c (Some "r") "$r0");
  Alcotest.(check bool) "unknown callee clobbers all" true (c (Some "zz") "$r9");
  Alcotest.(check bool) "non-slot names are never filtered" true (c (Some "g") "$x")

let check_command_calls () =
  let cc = Call_windows.command_calls in
  let t = Alcotest.(list (option string)) in
  Alcotest.check t "plain" [ Some "h" ] (cc "function mcaml:h");
  Alcotest.check t "execute run" [ Some "h" ]
    (cc "execute if score $x vars matches 1 run function mcaml:h");
  Alcotest.check t "return run, with storage" [ Some "g" ]
    (cc "return run function mcaml:g with storage mcaml:tmp args");
  Alcotest.check t "schedule is not a call" [] (cc "schedule function mcaml:h 1t");
  Alcotest.check t "tag / other namespace" [ None; None ]
    (cc "execute run function #minecraft:tick run function other:x");
  Alcotest.check t "no call" [] (cc "say hello")

let suite =
  [ ( "call_windows",
      [ Alcotest.test_case "bases, renaming, clobbers" `Quick check_windows;
        Alcotest.test_case "cmd! call edges" `Quick check_command_calls ] ) ]
