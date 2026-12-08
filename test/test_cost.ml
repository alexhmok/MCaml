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
  let cost = Cost.file_cost files in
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

let check_split_by_chain_cost () =
  (* Each line runs 2 guard subcommands + its command = 3. Budget 7
     leaves 6 for commands before the 1-cost `schedule`: two per chunk.
     The line model would have packed six per chunk. *)
  let g i = Printf.sprintf
      "execute if score $a vars matches 1 unless score $b vars matches 1 run say %d" i in
  let cmds = List.init 6 g in
  let out = with_env "MCAML_TICK_BUDGET" "7" (fun () ->
    Tick_split.run [ ("main", cmds) ]) in
  Alcotest.(check int) "chunks" 3 (List.length out);
  List.iter (fun (n, cs) ->
    let w = List.fold_left (fun a c ->
      a + Cost.line_cost ~callee:(fun _ -> 0) c) 0 cs in
    if w > 7 then Alcotest.failf "%s costs %d > 7" n w) out;
  let legacy = with_env "MCAML_COST_MODEL" "lines" (fun () ->
    with_env "MCAML_TICK_BUDGET" "7" (fun () ->
      Tick_split.run [ ("main", cmds) ])) in
  Alcotest.(check int) "legacy chunks" 1 (List.length legacy)

let check_calls_not_split () =
  (* A caller of a heavy synchronous function must never be cut around
     the call (the continuation would read a clobbered $ret / $rN a tick
     later): its own lines are cheap, whatever the callee costs. *)
  let heavy = List.init 100 (fun i -> Printf.sprintf "say %d" i) in
  let caller = [ "scoreboard players operation param_0 vars = $r0 vars";
                 "function mcaml:heavy";
                 "scoreboard players operation $r0 vars = $ret vars";
                 "function mcaml:heavy";
                 "scoreboard players operation $r1 vars = $ret vars" ] in
  let out = with_env "MCAML_TICK_BUDGET" "20" (fun () ->
    Tick_split.run [ ("heavy", heavy); ("caller", caller) ]) in
  Alcotest.(check (list string)) "caller untouched" caller
    (List.assoc "caller" out);
  Alcotest.(check bool) "no caller continuation" false
    (List.mem_assoc "caller__cont1" out)

let check_self_call_cut () =
  (* A loop's own back-edge (and a recursive call) costs its invocation
     only: one iteration, not two. *)
  let f = [ "say a"; "execute if score $r0 vars matches 1 run return run function mcaml:f" ] in
  let g = [ "say b"; "function mcaml:f"; "function mcaml:g" ] in
  let cost = Cost.file_cost [ ("f", f); ("g", g) ] in
  Alcotest.(check int) "loop = one iteration" (1 + 2) (cost "f");
  (* g: say(1) + call f (1 + 3) + self call (1) *)
  Alcotest.(check int) "recursion cut" 6 (cost "g");
  Alcotest.(check int) "f again" 3 (cost "f");
  (* tick_split must not cut a loop body before its back-edge because it
     priced the back-edge as a second iteration (12 <= 15 own cost). *)
  let body = List.init 10 (fun i -> Printf.sprintf "say %d" i)
             @ [ "execute if score $r0 vars matches 1 run return run function mcaml:lp" ] in
  let out = with_env "MCAML_TICK_BUDGET" "15" (fun () ->
    Tick_split.run [ ("lp", body) ]) in
  Alcotest.(check int) "loop body not split" 1 (List.length out)

let suite =
  [ ("cost chain model", [
      Alcotest.test_case "matches server-measured costs" `Quick
        check_measured_costs;
      Alcotest.test_case "tick_split cuts by chain cost" `Quick
        check_split_by_chain_cost;
      Alcotest.test_case "calls weigh their invocation only" `Quick
        check_calls_not_split;
      Alcotest.test_case "self call priced once" `Quick check_self_call_cut;
    ]) ]
