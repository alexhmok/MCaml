(* Source locations: the parser stamps compound expressions with
   (line, col) through the include line map, and Srcloc attributes an
   escaping exception to the INNERMOST location by exception identity —
   so a recovered error can never lend its location to a later one. *)

open Ast

let parse (src : string) : Ast.program =
  Srcloc.set_line_map [||];
  Parser.prog Lexer.read (Lexing.from_string src)

let loc_str = function
  | Some l -> Printf.sprintf "%d:%d" l.Srcloc.line l.Srcloc.col
  | None -> "none"

let body_of = function
  | [ Fun (_, _, _, b) ] -> b
  | _ -> Alcotest.fail "expected exactly one fun"

let check_binop_points_at_operator () =
  match body_of (parse "let f (x : int) : int =\n  x + 1\n") with
  | Loc (l, BinOp (Add, Var "x", Int 1)) ->
      Alcotest.(check string) "BinOp located at its operator" "2:5"
        (loc_str (Some l))
  | _ -> Alcotest.fail "body is not a located BinOp"

let check_atoms_unwrapped () =
  (* Shape matches on atom children (Var / Int / ...) across the
     pipeline rely on atoms never being wrapped. *)
  match body_of (parse "let f (x : int) : int = g x 3\n") with
  | Loc (_, Apply (Var "g", [ Var "x"; Int 3 ])) -> ()
  | _ -> Alcotest.fail "App args should be bare atoms"

let check_string_start () =
  (* A multi-line string literal: the Command is located at its opening
     quote's line, and the next expression's line accounts for the
     newline inside the literal. *)
  match body_of (parse "let f () : int =\n  let c = cmd! \"a\nb\" in\n  g 1\n") with
  | Loc (_, Let ("c", Loc (_, Command _), (Loc (l, Apply (Var "g", _))))) ->
      Alcotest.(check string) "line after a multi-line string" "4:3"
        (loc_str (Some l))
  | _ -> Alcotest.fail "unexpected shape"

let check_line_map () =
  (* Line 2 of the expanded text came from lib.mcaml line 7. *)
  Srcloc.set_line_map [| ("main.mcaml", 1); ("lib.mcaml", 7) |];
  let p = { Lexing.pos_fname = ""; pos_lnum = 2; pos_bol = 10; pos_cnum = 14 } in
  let l = Srcloc.of_lexpos p in
  Srcloc.set_line_map [||];
  Alcotest.(check string) "mapped" "lib.mcaml:7:5" (Srcloc.to_string l)

let l1 = { Srcloc.file = "a"; line = 1; col = 1 }
let l2 = { Srcloc.file = "a"; line = 2; col = 1 }

let check_innermost_wins () =
  match Srcloc.with_loc l1 (fun () ->
          Srcloc.with_loc l2 (fun () -> failwith "boom")) with
  | _ -> Alcotest.fail "expected Failure"
  | exception (Failure _ as e) ->
      Alcotest.(check string) "innermost" "2:1" (loc_str (Srcloc.loc_of_exn e));
      Alcotest.(check bool) "current restored" true (!Srcloc.current = None)

let check_recovered_error_does_not_leak () =
  (* Same constant message, raised twice: the first is caught inside l2,
     the second escapes from l1 only. Identity matching must report l1. *)
  let msg = "same message" in
  match Srcloc.with_loc l1 (fun () ->
          (try Srcloc.with_loc l2 (fun () -> failwith msg)
           with Failure _ -> ());
          failwith msg) with
  | _ -> Alcotest.fail "expected Failure"
  | exception (Failure _ as e) ->
      Alcotest.(check string) "outer location" "1:1"
        (loc_str (Srcloc.loc_of_exn e))

let check_tick_split_ignores_comments () =
  (* MCAML_DEBUG_INFO comments must not move tick_split's cut points:
     the debug file, comments removed, splits exactly like the plain one. *)
  Unix.putenv "MCAML_TICK_BUDGET" "4";
  let plain = List.init 10 (fun i -> Printf.sprintf "say %d" i) in
  let debug =
    List.concat_map (fun c -> [ "# f.mcaml:1"; c; "# f.mcaml:2" ]) plain in
  let strip = List.map (fun (n, cs) ->
    (n, List.filter (fun c -> not (String.starts_with ~prefix:"#" c)) cs)) in
  let a = Tick_split.run [ ("main", plain) ] in
  let b = strip (Tick_split.run [ ("main", debug) ]) in
  Unix.putenv "MCAML_TICK_BUDGET" "";
  Alcotest.(check (list (pair string (list string)))) "same chunks" a b;
  Alcotest.(check bool) "actually split" true (List.length a > 1)

let suite =
  [ ("srcloc", [
      Alcotest.test_case "binop at operator" `Quick check_binop_points_at_operator;
      Alcotest.test_case "atoms unwrapped" `Quick check_atoms_unwrapped;
      Alcotest.test_case "multi-line string" `Quick check_string_start;
      Alcotest.test_case "include line map" `Quick check_line_map;
      Alcotest.test_case "innermost location wins" `Quick check_innermost_wins;
      Alcotest.test_case "recovered error does not leak" `Quick
        check_recovered_error_does_not_leak;
      Alcotest.test_case "tick_split ignores comments" `Quick
        check_tick_split_ignores_comments;
    ]) ]
