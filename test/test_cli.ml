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

let test_warnings () =
  let c = parse [ "-w"; "all"; "prog.mcaml"; "-w"; "no-shadowing" ] in
  Alcotest.(check (option string)) "input" (Some "prog.mcaml") c.Cli.input;
  let w = List.fold_left (Warn.configure "-w") Warn.default_config
            c.Cli.warnings in
  Alcotest.(check bool) "later wins" false (List.mem Warn.Shadowing w.Warn.on);
  Alcotest.(check bool) "all" true
    (List.mem Warn.Unused_parameter w.Warn.on);
  Alcotest.(check (list string)) "-w=" [ "all" ]
    (parse [ "-w=all" ]).Cli.warnings;
  Alcotest.(check bool) "no-error" false
    (Warn.configure "-w" w "error,no-error").Warn.fatal;
  Alcotest.(check bool) "unknown name" true
    (match Warn.configure "-w" w "nope" with
     | _ -> false | exception Failure _ -> true)

(* What a cmd! takes from its executor. *)
let test_needs_context () =
  List.iter (fun (cmd, want) ->
    Alcotest.(check (option string)) cmd want (Warn.needs_context cmd))
    [ "say hi", None; "say hi @s", Some "@s"; "say ~ hi", None;
      "/setblock ~ ~1 ~ stone", Some "~"; "tp @a ^ ^ ^1", Some "^";
      "give @p stick", Some "@p"; "kill @e[distance=..5]", Some "distance=";
      "tellraw @a {\"selector\":\"@s\"}", Some "@s";
      "setblock 0 1 2 stone", None; "give @a stick", None;
      "execute as @a run say @s", None;
      "execute as @a run setblock ~ ~ ~ stone", Some "~";
      "execute at @a run setblock ~ ~ ~ stone", None;
      "execute at @a run say @s", Some "@s";
      "execute as @a at @s run tp @s ~ ~1 ~", None;
      "execute at @s run setblock ~ ~ ~ stone", Some "@s";
      "execute if entity @s run say hi", Some "@s";
      "execute positioned 0 0 0 run setblock ~ ~ ~ stone", None;
      "execute positioned 0 ~ 0 run say hi", Some "~";
      "execute positioned as @p run say hi", Some "@p";
      "execute rotated as @a run say @s", Some "@s";
      "execute positioned 0 64 0 summon armor_stand run tag @s add m", None;
      "execute summon pig run say @s", Some "its position";
      "tellraw @a {\"text\":\"mail me@some.org or see @photos\"}", None;
      "kill @e[type=pig,limit=1,sort=nearest]", Some "sort=nearest";
      "kill @e[type=pig,dx=3,dy=3]", Some "dx=";
      "kill @e[x=1,y=2,z=3,dx=3]", None;
      "tp 0 100 0", Some "its executor"; "tp @a 0 100 0", None;
      "tp @a[tag=x] ~ ~1 ~", Some "~"; "summon pig", Some "its position";
      "summon pig 0 1 2", None; "kill", Some "its executor" ]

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

let test_chain_limit () =
  let get args = (parse args).Cli.chain_limit in
  let check = Alcotest.(check (option int)) in
  check "absent" None (get [ "p.mcaml" ]);
  check "separate" (Some 10000000) (get [ "--chain-limit"; "10000000" ]);
  check "with =" (Some 5000) (get [ "--chain-limit=5000" ]);
  Alcotest.(check (option string)) "value is not the input" None
    (parse [ "--chain-limit"; "5000" ]).Cli.input;
  List.iter (fun args ->
    Alcotest.(check bool) (String.concat " " args) true (fails args))
    [ [ "--chain-limit" ]; [ "--chain-limit"; "0" ]; [ "--chain-limit=-5" ];
      [ "--chain-limit="; ]; [ "--chain-limit"; "10k" ];
      [ "--chain-limit=2147483648" ] ];
  Unix.putenv "MCAML_CHAIN_LIMIT" "7000";
  Fun.protect ~finally:(fun () -> Unix.putenv "MCAML_CHAIN_LIMIT" "")
    (fun () -> check "env" (Some 7000) (Cli.env_chain_limit ()));
  check "empty env" None (Cli.env_chain_limit ())

let test_removed_settings () =
  let v = "MCAML_YIELD_UNWIND" in
  Fun.protect ~finally:(fun () -> Unix.putenv v "") (fun () ->
    Unix.putenv v "0";
    Alcotest.(check bool) "old scheduler is an error" true
      (match Cli.reject_removed_settings () with
       | () -> false
       | exception Failure _ -> true);
    Unix.putenv v "1";
    Cli.reject_removed_settings ())

let suite =
  [ ( "cli",
      [ Alcotest.test_case "options and input" `Quick test_basic;
        Alcotest.test_case "-e value is not the input" `Quick
          test_value_not_positional;
        Alcotest.test_case "malformed options fail" `Quick test_errors;
        Alcotest.test_case "no entries" `Quick test_no_entries;
        Alcotest.test_case "--chain-limit" `Quick test_chain_limit;
        Alcotest.test_case "-w" `Quick test_warnings;
        Alcotest.test_case "what a cmd! needs" `Quick test_needs_context;
        Alcotest.test_case "removed settings" `Quick test_removed_settings ] ) ]
