(* yield_unwind (MCAML_YIELD_UNWIND=1): the file-level rewrite on a
   hand-built program — a loop [loop], a caller [f] that reaches it
   through a save/restore helper and through a guarded direct call, and
   an unrelated [g]. Pins the call-site rewrite, the transparent helper,
   the continuation files and the entry point's budget release. *)

let with_env k v f =
  Unix.putenv k v;
  Fun.protect f ~finally:(fun () -> Unix.putenv k "")

let restore =
  [ "execute store result score $r0 vars run data get storage mcaml:stk frames[-1].f0 1";
    "data remove storage mcaml:stk frames[-1]" ]

let program () =
  Yield_unwind.checkpoints ~guarded:[ ("loop", 10) ]
    [ ("loop", [ "say body"; "return run function mcaml:loop" ]);
      ("f", [ "scoreboard players set $r0 vars 1";
              "function mcaml:f_call1";
              "say after1";
              "execute if score $r0 vars matches 1 run function mcaml:loop";
              "say after2" ]);
      ("f_call1",
       [ "data modify storage mcaml:stk frames append value {}";
         "execute store result storage mcaml:stk frames[-1].f0 int 1 run \
          scoreboard players get $r0 vars";
         "function mcaml:loop" ] @ restore);
      ("g", [ "say no loop"; "function mcaml:h" ]);
      ("h", [ "say leaf" ]) ]

(* [c]: what the record's continuation costs at vanilla's chain cost —
   the helper's restores plus the segment up to the next site, + 2 (the
   dispatcher charges its own overhead separately). f__k0: segment
   `say after1` 1 + guarded call line 2, restores 2 + 1, + 2 = 8;
   f__s1: `say after2` 1 + the release's two lines 2, + 2 = 5. A loop
   record has c:0: the loop's own checkpoint charges it. *)
let record k c =
  Printf.sprintf
    "return run data modify storage mcaml:sched U append value \
     {k:\"%s\",c:%d}" k c

let release =
  [ "scoreboard players set $budget vars 0";
    "scoreboard players set $budget_tick vars -1" ]

let rewrite_shape () =
  with_env "MCAML_YIELD_K" "1" @@ fun () ->
  with_env "MCAML_TICK_COMMANDS" "1000" (fun () ->
    let out = Yield_unwind.rewrite ~public_targets:[ "f"; "g" ] (program ()) in
    let get n =
      match List.assoc_opt n out with
      | Some c -> c
      | None -> Alcotest.failf "missing file %s" n
    in
    let site3 =
      "execute if score $r0 vars matches 1 if function mcaml:loop run "
      ^ record "f__s1" 5 in
    Alcotest.(check (list string)) "loop checkpoint"
      [ "scoreboard players remove $budget vars 12";
        "execute if score $budget vars matches ..0 if function \
         mcaml:__budget_out run return run function mcaml:loop__yield";
        "say body"; "return run function mcaml:loop" ]
      (get "loop");
    (* Chain, not copy: f stops after its first site and hands off;
       the rest (and the release) lives only in the segments. *)
    Alcotest.(check (list string)) "caller: first site, then hand off"
      [ "scoreboard players set $r0 vars 1";
        "execute if function mcaml:f_call1 run " ^ record "f__k0" 8;
        "return run function mcaml:f__s0" ]
      (get "f");
    Alcotest.(check (list string)) "helper only propagates"
      ([ "data modify storage mcaml:stk frames append value {}";
         "execute store result storage mcaml:stk frames[-1].f0 int 1 run \
          scoreboard players get $r0 vars";
         "execute if function mcaml:loop run return 1" ] @ restore)
      (get "f_call1");
    Alcotest.(check (list string)) "k0 restores the helper frame, then s0"
      (restore @ [ "return run function mcaml:f__s0" ]) (get "f__k0");
    Alcotest.(check (list string)) "s0 runs to the next site, hands off"
      [ "say after1"; site3; "return run function mcaml:f__s1" ] (get "f__s0");
    Alcotest.(check (list string)) "s1 is the tail" ("say after2" :: release)
      (get "f__s1");
    Alcotest.(check (list string)) "non-yielding code untouched"
      [ "say no loop"; "function mcaml:h" ] (get "g");
    Alcotest.(check bool) "dispatcher emitted" true
      (List.mem_assoc "__resume" out && List.mem_assoc "__resume_call" out))

let no_loops_identity () =
  let files = [ ("f", [ "function mcaml:g" ]); ("g", [ "say x" ]) ] in
  Alcotest.(check (list (pair string (list string)))) "identity" files
    (Yield_unwind.rewrite ~public_targets:[ "f" ] files)

let layout_suffix () =
  let p = Alcotest.(option (pair string string)) in
  Alcotest.check p "segment" (Some ("f__body", "s3"))
    (Yield_unwind.private_suffix "f__body__s3");
  Alcotest.check p "k" (Some ("f", "k0")) (Yield_unwind.private_suffix "f__k0");
  Alcotest.check p "wrapper" (Some ("f_call1", "w1"))
    (Yield_unwind.private_suffix "f_call1__w1");
  Alcotest.check p "not ours" None (Yield_unwind.private_suffix "f__body")

(* One task at a time: every public entry refuses while a run is paused;
   an entry that is also re-entered (a loop: its own tail call and its
   resume record name it) moves behind a two-line wrapper, so the guard
   runs once per call. *)
let busy_guard () =
  with_env "MCAML_YIELD_K" "1" @@ fun () ->
  with_env "MCAML_TICK_COMMANDS" "1000" (fun () ->
    let files =
      Yield_unwind.checkpoints ~guarded:[ ("loop", 10) ]
        [ ("loop", [ "scoreboard players operation $r0 vars = param_0 vars";
                     "return run function mcaml:loop" ]);
          ("g", [ "say no loop" ]) ]
    in
    let out =
      Yield_unwind.rewrite ~public_targets:[ "loop" ]
        ~public_entries:[ "loop"; "g" ] files
    in
    let get n = try List.assoc n out with Not_found ->
      Alcotest.failf "missing file %s" n in
    let guard = "execute if score $busy vars matches 1 run return run \
                 function mcaml:__busy" in
    Alcotest.(check (list string)) "plain entry: guard first"
      [ guard; "say no loop" ] (get "g");
    Alcotest.(check (list string)) "loop entry: guard, then the loop"
      [ guard; "return run function mcaml:loop__e0" ] (get "loop");
    let inner = get "loop__e0" in
    Alcotest.(check bool) "loop's own tail call goes to the inner file" true
      (List.mem "return run function mcaml:loop__e0" inner);
    Alcotest.(check bool) "the loop's resume record names the inner file" true
      (List.exists (fun l -> l = "data modify storage mcaml:sched U append \
                                   value {k:\"loop__e0\",c:0}")
         (get "loop__yield"));
    Alcotest.(check bool) "a pause saves param_0 into its record" true
      (List.mem "execute store result storage mcaml:sched U[-1].p0 int 1 \
                 run scoreboard players get param_0 vars" (get "loop__yield"));
    Alcotest.(check bool) "the dispatcher restores it" true
      (List.exists (fun l -> l = "execute if data storage mcaml:sched cur.p0 \
                                   store result score param_0 vars run data \
                                   get storage mcaml:sched cur.p0")
         (get "__resume_run")))

(* Step 6: a tight loop is chained through K copies of itself so its
   checkpoint runs once per K iterations. Budget 1000 -> per-unit cap 50;
   one iteration of [loop] is priced 12 (the CFG floor 10 + 2), so
   K = 50 / 12 = 4: loop -> loop__u1 -> loop__u2 -> loop__u3 -> loop, and
   loop's checkpoint charges 4 x 12. *)
let k_chain () =
  with_env "MCAML_TICK_COMMANDS" "1000" (fun () ->
    let out =
      Yield_unwind.checkpoints ~guarded:[ ("loop", 10) ]
        [ ("loop", [ "say body"; "return run function mcaml:loop" ]) ]
    in
    let get n = try List.assoc n out with Not_found ->
      Alcotest.failf "missing file %s" n in
    Alcotest.(check (list string)) "loop: one checkpoint for 4 iterations"
      [ "scoreboard players remove $budget vars 48";
        "execute if score $budget vars matches ..0 if function \
         mcaml:__budget_out run return run function mcaml:loop__yield";
        "say body"; "return run function mcaml:loop__u1" ] (get "loop");
    Alcotest.(check (list string)) "copies chain on, no checkpoint"
      [ "say body"; "return run function mcaml:loop__u2" ] (get "loop__u1");
    Alcotest.(check (list string)) "the last copy returns to the loop"
      [ "say body"; "return run function mcaml:loop" ] (get "loop__u3");
    Alcotest.(check bool) "only K - 1 copies" false
      (List.mem_assoc "loop__u4" out);
    with_env "MCAML_YIELD_K" "1" (fun () ->
      let out1 =
        Yield_unwind.checkpoints ~guarded:[ ("loop", 10) ]
          [ ("loop", [ "say body"; "return run function mcaml:loop" ]) ] in
      Alcotest.(check bool) "MCAML_YIELD_K=1: no copies" false
        (List.mem_assoc "loop__u1" out1)))

let suite =
  [ ("yield_unwind",
     [ Alcotest.test_case "rewrite shape" `Quick rewrite_shape;
       Alcotest.test_case "busy guard" `Quick busy_guard;
       Alcotest.test_case "K-copy chain" `Quick k_chain;
       Alcotest.test_case "no checkpoint, no change" `Quick no_loops_identity;
       Alcotest.test_case "layout suffixes" `Quick layout_suffix ]) ]
