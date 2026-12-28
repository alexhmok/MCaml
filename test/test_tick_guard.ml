(* tick_guard: the 2-command per-iteration guard and its yield file.

   Pins the shape (two guard lines at the top of the loop's entry file —
   the __body file when LICM split the function — and a separate
   <target>__yield file holding the reset + schedule) and the per-loop
   limit, MCAML_TICK_COMMANDS / (body_cost + 2). *)

let with_env k v f =
  Unix.putenv k v;
  Fun.protect f ~finally:(fun () -> Unix.putenv k "")

let guarded_shape () =
  with_env "MCAML_TICK_COMMANDS" "1200" (fun () ->
    let files = [ ("loop", [ "say body"; "return run function mcaml:loop" ]);
                  ("other", [ "say other" ]) ] in
    let out = Tick_guard.run ~guarded:[ ("loop", 10) ] files in
    Alcotest.(check (list (pair string (list string))))
      "guard + yield file"
      [ ("loop",
         [ "scoreboard players add $tick_iters_loop vars 1";
           "execute if score $tick_iters_loop vars matches 100.. run \
            return run function mcaml:loop__yield";
           "say body"; "return run function mcaml:loop" ]);
        ("other", [ "say other" ]);
        ("loop__yield",
         [ "scoreboard players set $tick_iters_loop vars 0";
           "schedule function mcaml:loop 1t" ]) ]
      out)

let body_target () =
  with_env "MCAML_TICK_COMMANDS" "1200" (fun () ->
    let files = [ ("f", [ "function mcaml:f__body" ]);
                  ("f__body", [ "return run function mcaml:f__body" ]) ] in
    let out = Tick_guard.run ~guarded:[ ("f", 0) ] files in
    let get n = List.assoc n out in
    Alcotest.(check (list string)) "wrapper untouched"
      [ "function mcaml:f__body" ] (get "f");
    Alcotest.(check string) "guard in the body, limit 1200/2"
      "execute if score $tick_iters_f__body vars matches 600.. run \
       return run function mcaml:f__body__yield"
      (List.nth (get "f__body") 1);
    Alcotest.(check (list string)) "yield resumes the body"
      [ "scoreboard players set $tick_iters_f__body vars 0";
        "schedule function mcaml:f__body 1t" ]
      (get "f__body__yield"))

let disabled () =
  with_env "MCAML_NO_TICK_GUARD" "1" (fun () ->
    let files = [ ("loop", [ "say x" ]) ] in
    Alcotest.(check (list (pair string (list string)))) "identity" files
      (Tick_guard.run ~guarded:[ ("loop", 3) ] files))

let with_chain_limit n f =
  let old = !Cost.chain_limit in
  Cost.chain_limit := n;
  Fun.protect f ~finally:(fun () -> Cost.chain_limit := old)

(* The iteration limit in the guard line, for a body of 8 commands
   (10 with the guard's own two). *)
let limit_at chain =
  with_env "MCAML_TICK_COMMANDS" "" @@ fun () ->
  with_env "MCAML_LOOP_ITER_LIMIT" "" @@ fun () ->
  with_chain_limit chain @@ fun () ->
  let files = Tick_guard.run ~guarded:[ ("f", 8) ] [ ("f", [ "say x" ]) ] in
  Scanf.sscanf (List.nth (List.assoc "f" files) 1)
    "execute if score %s vars matches %d.. %s@!" (fun _ n _ -> n)

let chain_limit_scales () =
  let check = Alcotest.(check int) in
  check "default" 6000 (limit_at 65536);
  check "doubled" 12000 (limit_at 131072);
  check "small" 457 (limit_at 5000);
  (* a limit of 1 would yield before the first iteration, forever *)
  check "never below 2" 2 (limit_at 1)

let suite =
  [ ("tick_guard",
     [ Alcotest.test_case "guard shape and yield file" `Quick guarded_shape;
       Alcotest.test_case "LICM body is the target" `Quick body_target;
       Alcotest.test_case "MCAML_NO_TICK_GUARD" `Quick disabled;
       Alcotest.test_case "chain limit scales the budget" `Quick
         chain_limit_scales ]) ]
