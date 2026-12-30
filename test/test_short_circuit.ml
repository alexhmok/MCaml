(* && and ||: which ones still compute both sides, and tail calls on the
   right. What the programs do is tested against OCaml
   (scripts/tests/test_strings.mcaml, t_lazy..). *)

open Ast

(* How many And / Or are left, which compute both sides. *)
let both src =
  let n = ref 0 in
  let rec go e =
    (match e with BinOp ((And | Or), _, _) -> incr n | _ -> ());
    List.iter go (sub_exprs e) in
  List.iter (function Fun (_, _, _, e) -> go e | _ -> ())
    (Short_circuit.run (Test_storage.front src));
  !n

let test_both () =
  let check what want src = Alcotest.(check int) what want (both src) in
  let gone what e = check what 0 ("type t = { x : int; mutable y : bool }\n\
    let rec len n = if n = 0 then 0 else len (n - 1)\n\
    let say (n : int) = print_int n; true\n\
    let f (a : int) (r : t) (s : string) (p : int -> bool) = " ^ e) in
  gone "a call that recurses" "a > 0 && len a = 0";
  gone "a function value" "a > 0 && p a";
  gone "printing" "a > 0 && say a";
  gone "a store" "a > 0 || (r.y <- true; true)";
  gone "a store in a ref" "let c = ref 0 in a > 0 || (c := 1; true)";
  gone "allocation" "a > 0 && { x = 1; y = true }.y";
  gone "a position" "a > 0 && s.[a] = 'a'";
  gone "joining" "a > 0 && s ^ \"a\" = \"ba\"";
  gone "a command" "a > 0 && (cmd! \"say x\"; true)";
  gone "a match" "a > 0 && (match a with 1 -> true | _ -> false)";
  gone "nested" "a > 0 && (a > 1 || p a)";
  gone "an assertion" "a > 0 && (assert (a > 2); true)"

let test_reads () =
  let check what want src = Alcotest.(check int) what want (both src) in
  check "refs and elements" 1
    "let g = [| 1; 2 |]\nlet f a = let r = ref a in a > 0 && g.(a) > !r";
  check "fields and strings" 1
    "type t = { x : string }\nlet f (r : t) = r.x = \"a\" || String.length r.x > 3";
  check "only the right side counts" 1
    "let f (s : string) = s.[0] = 'a' || String.length s > 3";
  check "a small function" 1 "let p n = n mod 2 = 0\nlet f a = a > 0 && p a";
  check "a large one" 0
    ("let p n = " ^ String.concat " + " (List.init 25 (fun i -> string_of_int i ^ " * n"))
     ^ " > 5\nlet f a = a > 0 && p a");
  check "not" 1 "let f a b = a > 0 && not (b > a)"

let test_tail () =
  let calls src =
    let program = Storage.run (Short_circuit.run (Test_storage.front src)) in
    Knormal.seed_ref_env program;
    List.filter_map Codegen.compile_def_to_cfg program
    |> List.map (fun (cfg : Cfg.cfg_func) ->
      Array.fold_left (fun (calls, tails) (b : Cfg.block) ->
        (calls + List.length (List.filter (function
           | Cfg.ICall (_, f, _) -> f = cfg.fname | _ -> false) b.instrs),
         tails + (match b.term with Cfg.TTail _ -> 1 | _ -> 0)))
        (0, 0) cfg.blocks) in
  let check what want src =
    Alcotest.(check (list (pair int int))) what [ want ] (calls src) in
  check "&&" (0, 1) "let rec f n = n > 0 && f (n - 1)";
  check "||" (0, 1) "let rec f n = n = 0 || f (n - 1)";
  check "a chain" (0, 1) "let rec f n = n <> 7 && n > 0 && f (n - 1)";
  check "nested" (0, 1) "let rec f n = n = 0 || (n <> 7 && f (n - 1))";
  check "not on the left" (1, 0) "let rec f n = if n = 0 then true else f (n - 1) && n > 0"

let suite =
  [ ("short_circuit",
     [ Alcotest.test_case "one side" `Quick test_both;
       Alcotest.test_case "both sides" `Quick test_reads;
       Alcotest.test_case "tail calls" `Quick test_tail ]) ]
