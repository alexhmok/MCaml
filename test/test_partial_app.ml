(* Partial_app desugar pins: an under-applied call to a known top-level
   fun becomes let-temps (supplied args evaluate once) wrapping a
   Lambda whose body is the fully-applied call; exact/over-applied
   calls and array/ref-param targets are left alone; extra arguments go to
   the function a call returns. *)

open Ast

let parse (src : string) : Ast.program =
  List.map Ast.strip_locs_def
    (Parser.prog Lexer.read (Lexing.from_string src))

let run src = List.map Ast.strip_locs_def (Partial_app.run (parse src))

let body_of (name : string) (prog : Ast.program) : expr =
  match List.find_opt
          (function Fun (n, _, _, _) -> n = name | _ -> false) prog with
  | Some (Fun (_, _, _, b)) -> b
  | _ -> Alcotest.failf "no fun %s in program" name

let check_under_applied () =
  let prog = run (
    "let add (a : int) (b : int) : int = a + b\n\
     let main () : int = let g = add 1 in g 2\n") in
  match body_of "main" prog with
  | Let ("g",
      Let (t, Int 1,
        Lambda ([(p, TVar _)],
          App ("add", [Var t'; Var p']))),
      App ("g", [Int 2]))
    when t = t' && p = p' ->
      Alcotest.(check bool) "temp evaluates arg once, lambda closes over it"
        true (String.length t > 4 && String.sub t 0 4 = "__pa")
  | _ -> Alcotest.fail "under-applied add(1) did not desugar to temps+lambda"

let check_exact_untouched () =
  let src = "let add (a : int) (b : int) : int = a + b\n\
             let main () : int = add 1 2\n" in
  let prog = run src in
  match body_of "main" prog with
  | App ("add", [Int 1; Int 2]) -> ()
  | _ -> Alcotest.fail "fully-applied call was rewritten"

let check_curried () =
  (* what `f` does not take goes to the function it returns *)
  let prog = run
    "let add (a : int) = fun (b : int) -> a + b\n\
     let main () : int = add 1 2\n" in
  match body_of "main" prog with
  | Let (t, App ("add", [Int 1]), App (t', [Int 2])) when t = t' -> ()
  | _ -> Alcotest.fail "add 1 2 is not (add 1) 2"

let check_named_value () =
  let prog = run "let inc x = x + 1\nlet main () = map inc l\n" in
  match body_of "main" prog with
  | App ("map", [Lambda ([(p, _)], App ("inc", [Var p'])); Var "l"])
    when p = p' -> ()
  | _ -> Alcotest.fail "a function's name is not a value"

let check_tuple_hint () =
  match run "let add (a : int) (b : int) = a + b\nlet main () = add (1, 2)\n" with
  | exception Typing_core.Error m ->
      Alcotest.(check bool) "says how to write it" true
        (String.starts_with ~prefix:"add takes 2 arguments, written `add a b`" m)
  | _ -> Alcotest.fail "a tuple was accepted for an int"

let check_array_target_skipped () =
  (* arr params are not first-class; a temp can't hold one — skip *)
  let prog = run (
    "let dot (a : arr[int, 4]) (b : arr[int, 4]) : int = 0\n\
     let main () : int = let g = dot x in 0\n") in
  match body_of "main" prog with
  | Let ("g", App ("dot", [Var "x"]), _) -> ()
  | _ -> Alcotest.fail "array-param target should not desugar"

let check_zero_supplied () =
  (* the bare name eta-expands: no temps, all params become lambda binders *)
  let prog = run (
    "let add (a : int) (b : int) : int = a + b\n\
     let main () : int = let f = add in f 1 2\n") in
  match body_of "main" prog with
  | Let ("f", Lambda ([(p, _); (q, _)], App ("add", [Var p'; Var q'])), _)
    when p = p' && q = q' -> ()
  | _ -> Alcotest.fail "add() did not eta-expand to a 2-ary lambda"

let suite =
  [ ("partial_app", [
      Alcotest.test_case "under-applied desugars" `Quick check_under_applied;
      Alcotest.test_case "exact application untouched" `Quick check_exact_untouched;
      Alcotest.test_case "extra arguments go to the result" `Quick check_curried;
      Alcotest.test_case "named function as a value" `Quick check_named_value;
      Alcotest.test_case "tuple for two arguments" `Quick check_tuple_hint;
      Alcotest.test_case "array-param target skipped" `Quick check_array_target_skipped;
      Alcotest.test_case "zero-supplied eta-expands" `Quick check_zero_supplied;
    ]) ]
