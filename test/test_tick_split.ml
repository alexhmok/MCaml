(* tick_split with outlined if-arms (MCAML_OUTLINE_ARMS).

   An arm file runs synchronously inside its caller: the caller resumes
   on its next line as soon as the arm returns. So tick_split must never
   cut an arm file into scheduled continuations, and when it cuts the
   caller it must count each arm dispatch as the arm's whole body (the
   commands it can run this tick), not as one line. *)

let with_budget (b : int) (f : unit -> 'a) : 'a =
  Unix.putenv "MCAML_TICK_BUDGET" (string_of_int b);
  Fun.protect f ~finally:(fun () -> Unix.putenv "MCAML_TICK_BUDGET" "")

let says prefix n = List.init n (fun i -> Printf.sprintf "say %s%d" prefix i)

let dispatch arm =
  Printf.sprintf "execute if score $r0 vars matches 1 run function mcaml:%s" arm

(* Commands a chunk can run this tick: arm dispatches count their arm. *)
let rec weight files cmds =
  List.fold_left (fun acc c ->
    let arm =
      List.find_map (fun (n, body) ->
        if String.ends_with ~suffix:("function mcaml:" ^ n) c
        then Some body else None)
        (List.filter (fun (n, _) -> String.length n > 5
                                    && String.sub n 0 4 = "main"
                                    && n <> "main") files)
    in
    acc + 1 + (match arm with Some body -> weight files body | None -> 0))
    0 cmds

let check_arm_file_never_split () =
  let files = [ ("main", [ "say a"; dispatch "main__arm0" ]);
                ("main__arm0", says "x" 10) ] in
  let out = with_budget 4 (fun () -> Tick_split.run files) in
  Alcotest.(check (list string)) "arm file untouched"
    (says "x" 10) (List.assoc "main__arm0" out);
  Alcotest.(check bool) "no arm continuation" false
    (List.exists (fun (n, _) ->
       String.starts_with ~prefix:"main__arm0__cont" n) out)

let check_parent_counts_arm_bodies () =
  (* main is 4 lines but runs up to 5 commands: the dispatch runs a
     2-line arm. Budget 4 must split it, and no chunk may run more than
     the budget — which a one-line-per-dispatch count would allow. *)
  let files = [ ("main", [ "say a"; dispatch "main__arm0"; "say b"; "say c" ]);
                ("main__arm0", says "x" 2) ] in
  let out = with_budget 4 (fun () -> Tick_split.run files) in
  let chunks = List.filter (fun (n, _) ->
    n = "main" || String.starts_with ~prefix:"main__cont" n) out in
  Alcotest.(check bool) "split" true (List.length chunks > 1);
  List.iter (fun (n, cmds) ->
    let w = weight out cmds in
    if w > 4 then Alcotest.failf "%s runs %d commands > budget 4" n w)
    chunks;
  let rejoined = List.concat_map (fun (_, cmds) ->
    List.filter (fun c -> not (String.starts_with ~prefix:"schedule " c)) cmds)
    chunks in
  Alcotest.(check (list string)) "commands preserved in order"
    [ "say a"; dispatch "main__arm0"; "say b"; "say c" ] rejoined

let suite =
  [ ("tick_split arms", [
      Alcotest.test_case "arm file never split" `Quick check_arm_file_never_split;
      Alcotest.test_case "parent counts arm bodies" `Quick
        check_parent_counts_arm_bodies;
    ]) ]
