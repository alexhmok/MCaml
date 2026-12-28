(* MCAML_REWRITES: replacement of generated files before scheduling. *)
let files =
  [ ("f", [ "scoreboard players set $ret vars 1"; "function mcaml:g" ]);
    ("g", [ "say g" ]); ("g", [ "say g" ]) ]

let fails msg f =
  match f () with
  | _ -> Alcotest.fail (msg ^ ": expected Failure")
  | exception Failure _ -> ()

let t_files = Alcotest.(list (pair string (list string)))

let test_replace () =
  Alcotest.check t_files "no rewrites" files (Rewrites.apply [] files);
  Alcotest.check t_files "every copy of a shared file is replaced"
    [ List.hd files; ("g", [ "say h" ]); ("g", [ "say h" ]) ]
    (Rewrites.apply [ ("g", [ "say h" ]) ] files);
  Alcotest.check t_files "a call may be dropped"
    (("f", [ "say f" ]) :: List.tl files)
    (Rewrites.apply [ ("f", [ "say f" ]) ] files)

let test_reject () =
  fails "unknown file" (fun () -> Rewrites.apply [ ("nope", []) ] files);
  fails "new call" (fun () ->
    Rewrites.apply [ ("g", [ "function mcaml:f" ]) ] files);
  fails "new scheduled call" (fun () ->
    Rewrites.apply [ ("g", [ "schedule function mcaml:f 1t" ]) ] files)

let suite =
  [ ("rewrites",
     [ Alcotest.test_case "replace" `Quick test_replace;
       Alcotest.test_case "reject" `Quick test_reject ]) ]
