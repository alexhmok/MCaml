(* Strength-reduction invariants:
   - analysis: the canonical TCO'd loop yields basic IV i (param 0,
     step +1, latch = the self-tail block) and derived IV j = i*w + b;
   - rewrite: j's IBinOp becomes ICopy(j, carrier), the carrier is a
     $ref_sr_<n> slot advanced by the stride right before the latch's
     TTail, and the preheader computes carrier := param_0 * stride + base
     using only param_N reads and $ref_-namespaced temps (regalloc does
     not walk preheader_instrs, so any other name would be lost);
   - carriers and temps come from a GLOBAL counter: two SR'd functions
     never share a carrier or temp slot (nested-loop corruption fix);
   - a param reset by a second latch is not a basic IV (multi-latch
     poison), so nothing is rewritten;
   - the latch increment never reads a raw param_N (a non-tail call in
     the body overwrites it): a param stride goes through a preheader
     $ref_ copy;
   - a function that may re-enter itself through a non-tail call
     (directly, via another function, or via any closure application)
     is not rewritten (its global carrier would be re-initialised). *)

open Cfg
open Cfg_fixtures

(* loop f(i, n, w, b):  if i < n then (a[i*w + b] := i; f(i+1, n, w, b)) *)
let loop ?(fname = "f") ?(second_latch = false) ?(call = []) () =
  let header =
    mk_block 0
      [ ICopy ("i", "param_0"); ICopy ("n", "param_1"); ICopy ("w", "param_2");
        ICopy ("b", "param_3"); IBinOp ("c", Ast.Lt, "i", "n") ]
      (TBranch ("c", 1, 2, 3))
  in
  let body =
    mk_block 1 ~guards:[ ("c", Pos) ]
      ([ IBinOp ("m", Ast.Mult, "i", "w"); IBinOp ("j", Ast.Add, "m", "b");
        IArrSet ("arr1", "j", "i") ] @ call @ [ IConst ("one", 1);
        IBinOp ("i2", Ast.Add, "i", "one") ])
      (TTail (fname, [ "i2"; "n"; "w"; "b" ]))
  in
  if not second_latch then
    mk_func ~fname
      [ header; body;
        mk_block 2 ~guards:[ ("c", Neg) ] [ IConst ("$ret", 0) ] (TJump 3);
        mk_block 3 [] TRet ]
  else
    (* Else-arm is a second back edge that RESETS i to 0 (advancing n). *)
    mk_func ~fname
      [ header; body;
        mk_block 2 ~guards:[ ("c", Neg) ]
          [ IConst ("z", 0); IConst ("one'", 1);
            IBinOp ("n2", Ast.Add, "n", "one'") ]
          (TTail (fname, [ "z"; "n2"; "w"; "b" ]));
        mk_block 3 [] TRet ]

let check_analyze () =
  let t = Strength_reduce.analyze (loop ()) in
  (match t.Strength_reduce.basics with
   | [ b ] ->
       Alcotest.(check string) "iv" "i" b.Strength_reduce.iv_vreg;
       Alcotest.(check int) "param" 0 b.Strength_reduce.param_idx;
       Alcotest.(check int) "step" 1 b.Strength_reduce.step;
       Alcotest.(check (list int)) "latches" [ 1 ] b.Strength_reduce.latches
   | l -> Alcotest.failf "expected one basic IV, got %d" (List.length l));
  Alcotest.(check bool) "j is a derived IV" true
    (List.exists (fun d -> d.Strength_reduce.derived_dest = "j")
       t.Strength_reduce.deriveds)

let carrier_of (f : cfg_func) =
  match
    List.find_map (function
      | ICopy ("j", s) -> Some s
      | _ -> None) f.blocks.(1).instrs
  with
  | Some c -> c
  | None -> Alcotest.fail "j's def was not replaced by a carrier copy"

let check_rewrite () =
  let f = loop () in
  Alcotest.(check bool) "rewritten" true (Strength_reduce.run f);
  let carrier = carrier_of f in
  Alcotest.(check bool) "carrier in $ref_sr_ namespace" true
    (String.starts_with ~prefix:"$ref_sr_" carrier);
  Alcotest.(check bool) "no IBinOp left defining j" false
    (List.exists (fun i -> instr_def i = Some "j" &&
                           match i with IBinOp _ -> true | _ -> false)
       (all_instrs f));
  (* Latch: last instruction advances the carrier. *)
  (match List.rev f.blocks.(1).instrs with
   | IBinOp (d, Ast.Add, x, _) :: _ when d = carrier && x = carrier -> ()
   | _ -> Alcotest.fail "latch must end with carrier += stride");
  (* Preheader: well-formed in isolation and only reserved names. *)
  let defined = ref [] in
  List.iter (fun i ->
    List.iter (fun u ->
      if not (Cfg.param_index u <> None || List.mem u !defined) then
        Alcotest.failf "preheader reads %s before defining it" u)
      (instr_uses i);
    match instr_def i with
    | Some d ->
        if not (String.starts_with ~prefix:"$ref_" d) then
          Alcotest.failf "preheader defines non-$ref_ temp %s" d;
        defined := d :: !defined
    | None -> ()) f.preheader_instrs;
  Alcotest.(check bool) "preheader initialises the carrier" true
    (List.mem carrier !defined)

let check_global_counter () =
  let f = loop ~fname:"f" () and g = loop ~fname:"g" () in
  ignore (Strength_reduce.run f);
  ignore (Strength_reduce.run g);
  Alcotest.(check bool) "distinct carriers" true (carrier_of f <> carrier_of g);
  let defs h = List.filter_map instr_def h.preheader_instrs in
  Alcotest.(check bool) "disjoint preheader slots" true
    (not (List.exists (fun d -> List.mem d (defs g)) (defs f)))

let check_multi_latch () =
  let f = loop ~second_latch:true () in
  let t = Strength_reduce.analyze f in
  Alcotest.(check bool) "reset param is not a basic IV" false
    (List.exists (fun b -> b.Strength_reduce.iv_vreg = "i")
       t.Strength_reduce.basics);
  let before = all_instrs f in
  Alcotest.(check bool) "no rewrite" false (Strength_reduce.run f);
  Alcotest.(check bool) "untouched" true
    (all_instrs f = before && f.preheader_instrs = [])

(* loop body: ...; g(0); ... — the call writes param_0 for g. *)
let call_g = [ IConst ("z0", 0); ICall (None, "g", [ "z0" ]) ]

let check_param_stride () =
  let f = loop ~call:call_g () in
  let tbl = Hashtbl.create 2 in
  Hashtbl.replace tbl "g" (mk_func ~fname:"g" [ mk_block 0 [] TRet ]);
  Alcotest.(check bool) "rewritten" true (Strength_reduce.run ~fn_table:tbl f);
  let carrier = carrier_of f in
  match List.rev f.blocks.(1).instrs with
  | IBinOp (d, Ast.Add, x, stride) :: _ when d = carrier && x = carrier ->
      if Cfg.param_index stride <> None then
        Alcotest.failf "latch increment reads raw %s" stride;
      Alcotest.(check bool) "stride temp copies param_2 in the preheader"
        true (List.mem (ICopy (stride, "param_2")) f.preheader_instrs)
  | _ -> Alcotest.fail "latch must end with carrier += stride"

let check_reenter () =
  let self_call = [ IConst ("z0", 0); ICall (None, "f", [ "z0" ]) ] in
  let f = loop ~call:self_call () in
  Alcotest.(check bool) "self call: no rewrite" false (Strength_reduce.run f);
  let f = loop ~call:self_call () in
  let tbl = Hashtbl.create 2 in
  Hashtbl.replace tbl "f" f;
  Alcotest.(check bool) "self call with table: no rewrite" false
    (Strength_reduce.run ~fn_table:tbl f);
  (* Closure application in the body: treated as reaching anything. *)
  let f = loop ~call:[ IConst ("z0", 0); IApply (None, "clo", [ "z0" ]) ] () in
  Alcotest.(check bool) "IApply in body: no rewrite" false
    (Strength_reduce.run ~fn_table:(Hashtbl.create 1) f);
  (* Closure application in a callee. *)
  let f = loop ~call:call_g () in
  let tbl = Hashtbl.create 2 in
  Hashtbl.replace tbl "g"
    (mk_func ~fname:"g" [ mk_block 0 [ IApply (None, "clo", []) ] TRet ]);
  Alcotest.(check bool) "IApply in callee: no rewrite" false
    (Strength_reduce.run ~fn_table:tbl f);
  (* Indirect: f calls g, g calls f. *)
  let f = loop ~call:call_g () in
  let tbl = Hashtbl.create 2 in
  Hashtbl.replace tbl "g"
    (mk_func ~fname:"g" [ mk_block 0 [ ICall (None, "f", []) ] TRet ]);
  Hashtbl.replace tbl "f" f;
  Alcotest.(check bool) "mutual recursion: no rewrite" false
    (Strength_reduce.run ~fn_table:tbl f);
  (* No table: any call is assumed re-entrant. *)
  let f = loop ~call:call_g () in
  Alcotest.(check bool) "no table: no rewrite" false (Strength_reduce.run f)

let suite =
  [ ( "strength_reduce",
      [ Alcotest.test_case "IV analysis" `Quick check_analyze;
        Alcotest.test_case "carrier rewrite" `Quick check_rewrite;
        Alcotest.test_case "global carrier/temp counter" `Quick
          check_global_counter;
        Alcotest.test_case "multi-latch reset poisons IV" `Quick
          check_multi_latch;
        Alcotest.test_case "param stride survives body calls" `Quick
          check_param_stride;
        Alcotest.test_case "re-entrant loop declined" `Quick check_reenter ] ) ]
