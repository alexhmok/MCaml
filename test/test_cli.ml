(* Cli.parse: the one argv parser (4a). Options and the input file are
   read by the same walk, so `-o`, `-e` and the positional input can't
   disagree, and a malformed entry option is an error instead of a
   silently unpruned build. *)

let parse = Cli.parse

let fails args =
  match parse args with
  | _ -> false
  | exception Failure _ -> true

let test_basic () =
  let c = parse [ "prog.mcaml"; "-o"; "build"; "-e"; "main,step";
                  "--entry"; "g"; "--entry=h" ] in
  Alcotest.(check (option string)) "out" (Some "build") c.Cli.out_dir;
  Alcotest.(check (option string)) "input" (Some "prog.mcaml") c.Cli.input;
  Alcotest.(check (list string)) "entries" [ "main"; "step"; "g"; "h" ]
    c.Cli.entries

let test_value_not_positional () =
  (* the -e value is not mistaken for the input file *)
  let c = parse [ "-e"; "main"; "-o"; "out" ] in
  Alcotest.(check (option string)) "input" None c.Cli.input;
  Alcotest.(check (list string)) "entries" [ "main" ] c.Cli.entries

let test_errors () =
  List.iter (fun args ->
    Alcotest.(check bool) (String.concat " " args) true (fails args))
    [ [ "-e" ]; [ "-e"; "" ]; [ "-e"; " , " ]; [ "--entry=" ];
      [ "-o" ]; [ "-o"; "-e"; "main"; "prog.mcaml" ]; [ "-e"; "-o" ] ]

let test_no_entries () =
  let c = parse [ "prog.mcaml" ] in
  Alcotest.(check (list string)) "entries" [] c.Cli.entries

let suite =
  [ ( "cli",
      [ Alcotest.test_case "options and input" `Quick test_basic;
        Alcotest.test_case "-e value is not the input" `Quick
          test_value_not_positional;
        Alcotest.test_case "malformed options fail" `Quick test_errors;
        Alcotest.test_case "no entries" `Quick test_no_entries ] ) ]
