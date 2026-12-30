(* Folding of string operations, format parsing, and which `&&` / `||`
   become an `if`. *)
open Str_op

let show = function
  | `Const n -> Printf.sprintf "const %d" n
  | `Copy (V v) -> "copy " ^ v
  | `Copy (K n) -> Printf.sprintf "copy %d" n
  | `Op op -> "op " ^ to_string op

let same what want got =
  Alcotest.(check string) what (show want) (show got)

let test_fold () =
  Str_op.reset ();
  let l s = K (literal s) in
  let str s = `Const (literal s) in
  same "length" (`Const 3) (fold (Length (l "abc")));
  (* a length counts UTF-16 units, which this fold does not know *)
  same "length of accents" (`Op (Length (l "\xc3\xa9")))
    (fold (Length (l "\xc3\xa9")));
  same "join of constants" (str "a1trueb")
    (fold (Join [ Text "a"; Hole (Int, K 1); Hole (Bool, K 1);
                  Hole (Chr, K 98) ]));
  same "neighbours merge"
    (`Op (Join [ Text "ab"; Hole (Str, V "x"); Text "c" ]))
    (fold (Join [ Text "a"; Hole (Str, l "b"); Hole (Str, V "x");
                  Hole (Str, l ""); Text "c" ]));
  same "join of one string" (`Copy (V "x"))
    (fold (Join [ Hole (Str, l ""); Hole (Str, V "x") ]));
  same "one number is still made into text" (`Op (Join [ Hole (Int, V "x") ]))
    (fold (Join [ Hole (Int, V "x") ]));
  same "equal" (`Const 1) (fold (Equal (l "a", l "a")));
  same "compare" (`Const (-1)) (fold (Compare (l "a", l "ab")));
  same "get" (`Const 98) (fold (Get (0, l "abc", K 1)));
  same "sub" (str "bc") (fold (Sub (0, l "abc", K 1, K 2)));
  same "make" (str "xx") (fold (Make (0, K 2, K 120)));
  (* what stops the program stays *)
  List.iter (fun op -> same "a failure stays" (`Op op) (fold op))
    [ Get (0, l "abc", K 3); Get (0, l "abc", K (-1)); Sub (0, l "abc", K 2, K 2);
      Sub (0, l "abc", K 0, K (-1)); Make (0, K (-1), K 120); Chr (0, K 256) ];
  Alcotest.(check int) "equal literals share a cell" (literal "q") (literal "q")

let test_leaves_open () =
  let check what want ps =
    Alcotest.(check bool) what want (leaves_open ps) in
  check "no newline" true [ Text "a" ];
  check "newline last" false [ Hole (Int, V "x"); Text "a\n" ];
  check "text after it" true [ Text "a\nb" ];
  check "a value after it" true [ Text "a\n"; Hole (Str, V "x") ]

let test_format () =
  let open Builtins in
  let ok f want =
    Alcotest.(check bool) f true (parse_format f = want) in
  ok "" [];
  ok "a%d%s\n" [ Text "a"; Hole Int; Hole Str; Text "\n" ];
  ok "100%% %c%b%!" [ Text "100% "; Hole Chr; Hole Bool; Flush ];
  List.iter (fun f ->
      match parse_format f with
      | _ -> Alcotest.failf "%S was accepted" f
      | exception Failure _ -> ())
    [ "%"; "a%"; "%5d"; "%q"; "%f"; "%-3s"; "%.2f" ]

(* Counts the `&&` / `||` left in a program after partial application. *)
let strict src =
  let prog = Parser.prog Lexer.read (Lexing.from_string src) in
  let prog = List.map (Alpha.h Alpha.M.empty) (Desugar.run prog) in
  let prog = Partial_app.run prog in
  let n = ref 0 in
  let rec walk e =
    (match e with Ast.BinOp ((Ast.And | Ast.Or), _, _) -> incr n | _ -> ());
    List.iter walk (Ast.sub_exprs e) in
  List.iter (function Ast.Fun (_, _, _, e) -> walk e | _ -> ()) prog;
  !n

let test_short_circuit () =
  let check what want src = Alcotest.(check int) what want (strict src) in
  check "no strings: strict" 1 "let f (a : int) = a > 0 && 10 / a > 1\n";
  check "a position may be wrong" 0
    "let f (s : string) = String.length s > 0 && s.[0] = 'a'\n";
  check "only the right side counts" 1
    "let f (s : string) = s.[0] = 'a' || String.length s > 3\n";
  check "through a function" 0
    "let p (n : int) = print_int n; true\nlet f (n : int) = n > 0 && p n\n";
  check "string operations that cannot fail" 1
    "let f (s : string) = s ^ \"a\" = \"ba\" && s < \"c\"\n"

let suite =
  [ ("strings",
     [ Alcotest.test_case "constant folding" `Quick test_fold;
       Alcotest.test_case "what a print leaves open" `Quick test_leaves_open;
       Alcotest.test_case "formats" `Quick test_format;
       Alcotest.test_case "&& and ||" `Quick test_short_circuit ]) ]
