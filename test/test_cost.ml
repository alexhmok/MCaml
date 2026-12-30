(* Cost's maxCommandChainLength model against the per-form costs a
   vanilla 26.3 server measured (verify/tests/chain_cost/, `# cost: N`
   headers, PR #18). The compiler prices a line as if every guard
   passes, so it must equal the measured cost when the guards do pass
   and bound it from above when one fails ("fail" cases) or a guarded
   `return` may end the function early. *)

let rec find_root dir =
  let cand = Filename.concat dir "verify/tests/chain_cost" in
  if Sys.file_exists cand then cand
  else
    let up = Filename.dirname dir in
    if up = dir then failwith "verify/tests/chain_cost not found"
    else find_root up

let read_lines path =
  let ic = open_in path in
  let rec go acc =
    match input_line ic with
    | l -> go (String.trim l :: acc)
    | exception End_of_file -> close_in ic; List.rev acc
  in
  go []

let check_measured_costs () =
  let dir = find_root (Sys.getcwd ()) in
  let names =
    Sys.readdir dir |> Array.to_list
    |> List.filter (fun f -> Filename.check_suffix f ".mcfunction")
    |> List.sort compare in
  let files = List.map (fun f ->
    (Filename.chop_suffix f ".mcfunction",
     read_lines (Filename.concat dir f))) names in
  let tbl = Hashtbl.create 64 in
  List.iter (fun (n, c) -> Hashtbl.replace tbl n c) files;
  let price = Cost.cost_table tbl ~stop:(fun _ -> false) in
  let cost n = price (Hashtbl.find tbl n) in
  let n = ref 0 in
  List.iter (fun (name, lines) ->
    if String.starts_with ~prefix:"c_" name then begin
      let measured =
        List.find_map (fun l ->
          Scanf.sscanf_opt l "# cost: %d" (fun c -> c)) lines in
      match measured with
      | None -> ()
      | Some m ->
          incr n;
          (* +1: the top-level invocation of the case itself. *)
          let est = 1 + cost name in
          let gate_fails =
            let re = "fail" in
            let k = String.length re and s = name in
            let rec has i = i + k <= String.length s
                            && (String.sub s i k = re || has (i + 1)) in
            (has 0 && name <> "c_failing_cmd")
            || name = "c_nested_execute"   (* outer gate fails *)
            (* lines after an unguarded return never run *)
            || Cost.contains name "return"
            (* a guarded return may end the function early *)
            || List.exists (fun l ->
                 String.starts_with ~prefix:"execute " l
                 && Option.is_some (String.index_opt l 'r')
                 && (let k = " return " in
                     let rec h i = i + 8 <= String.length l
                                   && (String.sub l i 8 = k || h (i + 1)) in
                     h 0)) lines in
          if gate_fails then begin
            if est < m then
              Alcotest.failf "%s: estimate %d < measured %d" name est m
          end else
            Alcotest.(check int) name m est
    end) files;
  if !n < 20 then Alcotest.failf "only %d cost cases found" !n

let with_env k v f =
  Unix.putenv k v;
  Fun.protect f ~finally:(fun () -> Unix.putenv k "")

let split budget files =
  with_env "MCAML_TICK_BUDGET" (string_of_int budget) (fun () ->
    Tick_split.run files)

let guarded i =
  Printf.sprintf "execute if score $a vars matches 1 unless score $b vars \
                  matches 1 run say %d" i

let check_split_by_chain_cost () =
  (* Each line charges 2 guard subcommands + its command = 3. Budget 7
     leaves 6 before the cut line: two per chunk. By lines all six fit. *)
  let files = [ ("main", List.init 6 guarded) ] in
  Alcotest.(check int) "chunks" 3 (List.length (split 7 files));
  List.iter (fun k ->
    let v = if k = "MCAML_YIELD_UNWIND" then "0" else "1" in
    (* restore the default: "" is neither "0" nor "1" *)
    Alcotest.(check int) (k ^ ": by lines") 1
      (List.length (with_env k v (fun () -> split 7 files))))
    [ "MCAML_SPLIT_BY_LINES"; "MCAML_YIELD_UNWIND" ]

let check_callees_counted () =
  let say n = List.init n (fun i -> Printf.sprintf "say %d" i) in
  let call = "function mcaml:g" in
  (* g costs 10 + its invocation: two calls per 30-command chunk. *)
  let out = split 30 [ ("g", say 10); ("f", [ call; call; call; call ]) ] in
  Alcotest.(check int) "f is cut between calls" 3
    (List.length (List.filter (fun (n, _) -> n <> "g") out) + 1);
  (* A callee that is cut itself charges its own chunks. *)
  let out = split 30 [ ("g", say 100); ("f", [ call; call; call; call ]) ] in
  Alcotest.(check (list string)) "f untouched" [ call; call; call; call ]
    (List.assoc "f" out);
  (* A self call costs its invocation only. *)
  let loop = say 12 @ [ "return run function mcaml:lp" ] in
  Alcotest.(check int) "loop body not cut" 1
    (List.length (split 15 [ ("lp", loop) ]))

(* The dispatcher's files, for [n] lambdas of 2 captures and 1 argument. *)
let check_dispatch_cost () =
  let n = 5 in
  let shape code =
    { Closure_layout.code; fname = Printf.sprintf "lam%d" code;
      n_captured = 2; n_args = 1 } in
  let by_code = Array.init n shape in
  let shapes = Hashtbl.create 8 in
  Array.iter (fun s ->
    Hashtbl.replace shapes s.Closure_layout.fname s) by_code;
  let layout = { Closure_layout.shapes; by_code } in
  let tbl = Hashtbl.create 8 in
  List.iter (fun (f, c) -> Hashtbl.replace tbl f c)
    (Codegen_helpers.apply_dispatch_files (List.init n Fun.id));
  Array.iter (fun s ->
    Hashtbl.replace tbl
      (Printf.sprintf "apply_dispatch_%d" s.Closure_layout.code)
      (Codegen_helpers.apply_dispatch_trampoline_body 2 1
         s.Closure_layout.fname)) by_code;
  let price = Cost.cost_table tbl ~stop:(fun _ -> false) in
  (* one argument: a copy at the call and one in the trampoline *)
  Alcotest.(check int) "one branch, not all"
    (Closure_layout.max_overhead layout + 2)
    (price (Codegen_helpers.cmd_apply "$r0" [ "$r1" ]));
  (* a direct call: 3 copies and the call *)
  (* pricing the branches equals pricing the line they become *)
  let jump = Hashtbl.find tbl "apply_jump" in
  Alcotest.(check (list string)) "lowered"
    [ "$return run function mcaml:apply_dispatch_$(code)" ]
    (Codegen_helpers.lower_apply_jump jump);
  Alcotest.(check (list int)) "no jump for 0 or 1 shapes, one for 2" [ 1; 1; 2 ]
    (List.map (fun codes ->
       List.length (Codegen_helpers.apply_dispatch_files codes))
       [ []; [ 3 ]; [ 3; 5 ] ]);
  Alcotest.(check int) "same price"
    (Cost.cmd_cost (List.hd (Codegen_helpers.lower_apply_jump jump)) + 6)
    (price jump);
  Alcotest.(check (option int)) "extra of the last"
    (Some (Closure_layout.max_overhead layout + 2 - 4))
    (Closure_layout.extra_per_call layout "lam4");
  Alcotest.(check (option int)) "a single shape needs no jump"
    (Some (Closure_layout.max_overhead layout + 2 - 4 - 1))
    (Closure_layout.extra_per_call ~live:(( = ) "lam4") layout "lam4");
  Alcotest.(check (option int)) "never dispatched" None
    (Closure_layout.extra_per_call layout "other")

let suite =
  [ ("cost chain model",
     [ Alcotest.test_case "matches server-measured costs" `Quick
         check_measured_costs;
       Alcotest.test_case "tick_split cuts by chain cost" `Quick
         check_split_by_chain_cost;
       Alcotest.test_case "closure dispatch" `Quick check_dispatch_cost;
       Alcotest.test_case "callees count" `Quick check_callees_counted ]) ]
