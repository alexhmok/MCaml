(* MCAML_REWRITES: replacement of generated files before scheduling. *)
let files =
  [ ("f", [ "scoreboard players set $ret vars 1"; "function mcaml:g" ]);
    ("g", [ "say g" ]); ("g", [ "say g" ]) ]

let fails msg f =
  match f () with
  | _ -> Alcotest.fail (msg ^ ": expected Failure")
  | exception Failure _ -> ()

let t_files = Alcotest.(list (pair string (list string)))

let apply = Rewrites.apply ~guarded:[]
let t_loops = Alcotest.(list string)

let test_replace () =
  let same = Alcotest.check t_files in
  same "no rewrites" files (fst (apply [] files));
  same "every copy of a shared file is replaced"
    [ List.hd files; ("g", [ "say h" ]); ("g", [ "say h" ]) ]
    (fst (apply [ ("g", [ "say h" ]) ] files));
  same "a call may be dropped"
    (("f", [ "say f" ]) :: List.tl files)
    (fst (apply [ ("f", [ "say f" ]) ] files));
  same "a private file is added"
    (("f", [ "function mcaml:f__fast" ]) :: List.tl files
     @ [ ("f__fast", [ "function mcaml:g" ]) ])
    (fst (apply [ ("f", [ "function mcaml:f__fast" ]);
                  ("f__fast", [ "function mcaml:g" ]) ] files))

(* Loops and recursions the rewrites add need a checkpoint. *)
let test_loops () =
  let loops ?(guarded = []) rs = List.map fst (snd (Rewrites.apply ~guarded rs files)) in
  let check = Alcotest.check t_loops in
  check "none" [] (loops [ ("g", [ "say h" ]) ]);
  check "own loop" [ "f__l" ]
    (loops [ ("f", [ "function mcaml:f__l" ]);
             ("f__l", [ "return run function mcaml:f__l" ]) ]);
  check "through an old file" [ "g" ] (loops [ ("g", [ "function mcaml:f" ]) ]);
  check "scheduled" [ "g" ] (loops [ ("g", [ "schedule function mcaml:f 1t" ]) ]);
  check "already guarded" []
    (loops ~guarded:[ "f" ] [ ("g", [ "function mcaml:f" ]) ])

let test_reject () =
  fails "unknown file" (fun () -> apply [ ("nope", []) ] files);
  fails "unknown call" (fun () -> apply [ ("g", [ "function mcaml:h" ]) ] files);
  fails "reserved name" (fun () -> apply [ ("f__s1", []) ] files);
  fails "a wrapper may not become the loop" (fun () ->
    apply [ ("w", [ "return run function mcaml:w" ]) ]
      [ ("w", [ "function mcaml:w__body" ]); ("w__body", [ "say x" ]) ]);
  fails "a loop must mention the parameters its exits use" (fun () ->
    apply [ ("f__l", [ "execute if score param_0 vars matches 1 run return run function mcaml:f__e";
                       "return run function mcaml:f__l" ]);
            ("f__e", [ "scoreboard players operation $ret vars = param_1 vars" ]) ] files)

let suite =
  [ ("rewrites",
     [ Alcotest.test_case "replace" `Quick test_replace;
       Alcotest.test_case "loops" `Quick test_loops;
       Alcotest.test_case "reject" `Quick test_reject ]) ]
