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

let suite =
  [ ("tick_guard",
     [ Alcotest.test_case "guard shape and yield file" `Quick guarded_shape;
       Alcotest.test_case "LICM body is the target" `Quick body_target;
       Alcotest.test_case "MCAML_NO_TICK_GUARD" `Quick disabled ]) ]
