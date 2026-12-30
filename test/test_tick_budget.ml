(* tick_budget: the per-tick budget, its settings, and the file a
   checkpoint goes into. *)

let with_env k v f =
  Unix.putenv k v;
  Fun.protect f ~finally:(fun () -> Unix.putenv k "")

let budget_at chain =
  let old = !Cost.chain_limit in
  Cost.chain_limit := chain;
  Fun.protect Tick_budget.tick_commands
    ~finally:(fun () -> Cost.chain_limit := old)

let budget () =
  let check = Alcotest.(check int) in
  with_env "MCAML_TICK_COMMANDS" "" (fun () ->
    check "default" 60000 (budget_at 65536);
    check "doubled" 120000 (budget_at 131072);
    check "small" 4577 (budget_at 5000);
    check "never below 1" 1 (budget_at 1));
  with_env "MCAML_TICK_COMMANDS" "1200" (fun () ->
    check "set explicitly" 1200 (budget_at 5000))

let entry_file () =
  let check = Alcotest.(check string) in
  check "plain" "f" (Tick_budget.entry_file_name [ ("f", []) ] "f");
  check "LICM body" "f__body"
    (Tick_budget.entry_file_name [ ("f", []); ("f__body", []) ] "f")

let disabled () =
  let files = [ ("loop", [ "say x"; "return run function mcaml:loop" ]) ] in
  let run () = Yield_unwind.checkpoints ~guarded:[ ("loop", 3) ] files in
  with_env "MCAML_NO_TICK_GUARD" "1" (fun () ->
    Alcotest.(check (list (pair string (list string)))) "identity" files (run ()));
  Alcotest.(check bool) "on by default" true (run () <> files)

let suite =
  [ ("tick_budget",
     [ Alcotest.test_case "chain limit scales the budget" `Quick budget;
       Alcotest.test_case "file of a checkpoint" `Quick entry_file;
       Alcotest.test_case "MCAML_NO_TICK_GUARD" `Quick disabled ]) ]
