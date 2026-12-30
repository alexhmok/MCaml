(* mcamlfmt (Mcfmt) pins: precedence-correct printing (a random-AST
   round trip plus hand-picked parse traps), surface forms recovered
   from the source (pipes, unary minus, destructuring let, list
   literals), comment re-attachment, include directives, idempotence.
   The corpus-wide gate (every repo .mcaml, including compiled-output
   identity) is tools/verify_fmt.py, run by verify_canary.py. *)

open Ast

let parse (src : string) : Ast.program =
  List.map Ast.strip_locs_def (Parser.prog Lexer.read (Lexing.from_string src))

let fmt s = Mcfmt.format_string s

let check_verify name src =
  match Mcfmt.verify src with
  | [] -> ()
  | errs -> Alcotest.failf "%s: %s\n--- input ---\n%s--- output ---\n%s" name
              (String.concat "; " errs) src (try fmt src with _ -> "<exn>")

let check_fmt name src expected =
  let out = fmt src in
  if out <> expected then
    Alcotest.failf "%s:\n--- expected ---\n%s--- got ---\n%s" name expected out;
  check_verify name src

(* ---- random ASTs: print with no source, parse back, compare -------- *)

let rnd = Random.State.make [| 6 |]
let pick l = List.nth l (Random.State.int rnd (List.length l))
let chance n = Random.State.int rnd n = 0

let gen_typ () =
  pick [ TInt; TBool; TFloat; TUnit; TFun ([ TInt ], TBool); TFun ([], TInt);
         TFun ([ TInt; TBool ], TInt); TFun ([ TFun ([ TInt ], TInt) ], TInt);
         TTuple [ TInt; TBool ]; TAdt ("t", []); TAdt ("option", [ TInt ]);
         TAdt ("either", [ TInt; TBool ]); TList TInt; TList TFloat;
         TArrStatic (TFloat, 3); TMat (TInt, 2, 2); TRef TInt; TArray TInt;
         TFun ([ TTuple [ TInt; TInt ] ], TInt) ]

let gen_param () =
  (pick [ "x"; "y1"; "acc" ],
   if chance 3 then TVar (ref None) else gen_typ ())

let rec gen_pat d =
  if d = 0 then pick [ PWild; PVar "p"; PInt 3; PInt (-2); PCtor ("A", []); PNil ]
  else
    match Random.State.int rnd 8 with
    | 0 -> PCtor ("B", List.init (1 + Random.State.int rnd 2) (fun _ -> gen_pat (d - 1)))
    | 1 -> PCons (gen_pat (d - 1), gen_pat (d - 1))
    | 2 -> PTuple [ gen_pat (d - 1); gen_pat (d - 1) ]
    | 3 -> PRecord [ ("f", gen_pat (d - 1)); ("g", gen_pat (d - 1)) ]
    | 4 -> PAs (gen_pat (d - 1), "whole")
    | 5 ->
        let alts = function POr ps -> ps | p -> [ p ] in
        POr (alts (gen_pat (d - 1)) @ alts (gen_pat (d - 1)))
    | _ -> gen_pat 0

let atom () =
  pick [ Int 0; Int 7; Int (-3); Float 0.5; Float (-1.25); Float 2.7182769775390625;
         Bool true; Var "x"; Var "zz"; Unit; Nil; Command "say \"hi\" \\o/";
         Selector "@a"; Selector "@e[type=cow]"; Str "s\tq";
         Coord (Abs 1.0, Rel None, Local (Some (-2.5)));
         Coord (Rel (Some 3.0), Abs (-4.0), Local None) ]

let binops = [ Add; Sub; Mult; Div; Mod; FAdd; FSub; FMult; FDiv; Eq; Neq; Lt;
               Leq; Gt; Geq; And; Or ]

let rec gen d =
  if d = 0 || chance 4 then atom ()
  else
    let g () = gen (d - 1) in
    match Random.State.int rnd 36 with
    | 0 | 1 -> BinOp (pick binops, g (), g ())
    | 2 -> BinOp (Sub, Int 0, g ())
    | 3 -> Let (pick [ "a"; "b" ], g (), g ())
    | 4 -> If (g (), g (), g ())
    | 5 -> App (pick [ "f"; "g"; "Some" ], List.init (Random.State.int rnd 3) (fun _ -> g ()))
    | 6 -> Seq (g (), g ())
    | 7 -> Array (List.init (Random.State.int rnd 3) (fun _ -> g ()))
    | 8 -> Index1 (g (), g ())
    | 9 -> Index1 (Index1 (g (), g ()), g ())
    | 10 -> RefSet (g (), g ())
    | 11 -> Ref (g ())
    | 12 -> Deref (g ())
    | 13 -> For ("i", g (), g (), g ())
    | 14 -> Cons (g (), g ())
    | 15 -> Region (ref TUnit, g ())
    | 16 -> Match (g (), List.init (1 + Random.State.int rnd 3) (fun _ -> gen_arm g))
    | 17 -> Tuple [ g (); g () ]
    | 18 -> Record [ ("f", g ()); ("g", g ()) ]
    | 19 -> Field (g (), "f")
    | 20 -> Lambda (List.init (Random.State.int rnd 3) (fun _ -> gen_param ()), g ())
    | 21 -> BinOp (FSub, Float 0.0, g ())
    | 22 | 23 -> Sugar (IfThen (g (), g ()))
    | 24 -> Sugar (While (g (), g ()))
    | 25 -> Sugar (Downto ("i", g (), g (), g ()))
    | 26 -> Sugar (Update (g (), [ ("f", g ()); ("g", g ()) ]))
    | 27 -> Sugar (Update (pick [ Var "x"; Field (Deref (Var "x"), "f");
                                  Deref (Field (Var "x", "f"));
                                  App ("f", [ g () ]) ], [ ("f", g ()) ]))
    | 28 -> Sugar (Function (List.init (1 + Random.State.int rnd 3)
                               (fun _ -> gen_arm g)))
    | 29 -> Sugar (Append (g (), g ()))
    | 30 | 31 ->
        Sugar (Bit (pick [ Land; Lor; Lxor; Lsl; Lsr; Asr ], g (), g ()))
    | 32 -> Sugar (Lnot (g ()))
    | 35 -> Sugar (CallField (g (), "f", List.init (Random.State.int rnd 3) (fun _ -> g ())))
    | 33 -> LetFun (false, [ gen_local g ], g ())
    | 34 -> LetFun (true, List.init (1 + Random.State.int rnd 2)
                            (fun _ -> gen_local g), g ())
    | _ -> atom ()

and gen_arm g =
  (gen_pat 2, if chance 3 then When (g (), g ()) else g ())

and gen_local g =
  (pick [ "go"; "aux" ],
   List.init (Random.State.int rnd 3) (fun _ -> gen_param ()),
   (if chance 2 then TVar (ref None) else gen_typ ()), g ())

let gen_type_def () =
  match Random.State.int rnd 3 with
  | 0 -> TypeAlias ("s", pick [ []; [ "a" ]; [ "a"; "b" ] ], gen_typ ())
  | 1 -> TypeDecl ("t", [ "a" ], [ ("A", []); ("B", [ TInt; TParam "a" ]) ])
  | _ -> RecordDecl ("r", [ ("f", TInt); ("g", TList TInt) ])

let gen_def () =
  match Random.State.int rnd 8 with
  | 6 -> gen_type_def ()
  | 7 -> TypeRec (List.init (2 + Random.State.int rnd 2) (fun _ -> gen_type_def ()))
  | 0 -> Val ("v", gen 4)
  | 1 -> TypeDecl ("t", pick [ []; [ "a" ]; [ "a"; "b" ] ],
                   [ ("A", []); ("B", [ TInt; TTuple [ TInt; TBool ] ]);
                     ("C", [ TParam "a"; TFun ([ TInt ], TInt) ]) ])
  | 2 -> RecordDecl ("r", [ ("f", TInt); ("g", TList TInt) ])
  | _ ->
      Fun ("main", List.init (Random.State.int rnd 3) (fun _ -> gen_param ()),
           (if chance 2 then TVar (ref None) else gen_typ ()), gen 5)

let random_roundtrip () =
  for _ = 1 to 3000 do
    let p = List.init (1 + Random.State.int rnd 3) (fun _ -> gen_def ()) in
    let s = Mcfmt.program_to_string p in
    let back = try parse s with e ->
      Alcotest.failf "printed program does not parse (%s):\n%s" (Printexc.to_string e) s in
    if back <> p then Alcotest.failf "round trip changed the AST:\n%s" s;
    (* source-aware formatting of the canonical text is a fixed point *)
    let f = fmt s in
    if f <> s then Alcotest.failf "canonical text not a fixed point:\n%s--- got ---\n%s" s f
  done

(* ---- hand-picked parse traps --------------------------------------- *)

let traps () =
  List.iter
    (fun (name, src) -> check_verify name src)
    [ ("else swallows binop", "fun f(c) = (if c then 1 else 2) + 3\n");
      ("let body swallows seq", "fun f() = (let x = 1 in x); g()\n");
      ("match in non-last arm", "fun f(x, y) = match x with | A -> (match y with | B -> 1 | C -> 2) | D -> 3\n");
      ("lambda before seq", "fun f() = (fun () -> 1); 2\n");
      ("match before seq", "fun f(x) = (match x with A -> 1); 2\n");
      ("pipe after if", "fun f(c) = (if c then 1 else 2) |> g\n");
      ("pipe chain", "fun f(x) = x |> g |> h(1, 2)\n");
      ("prefix vs postfix", "fun f(r, a) = !r.(0) + !(a.(1)) + (-x).(2) + -a.(3)\n");
      ("unary minus literal", "fun f(x) = 0 - 5 + -5 + -(5) + (0 - x) + -x + 0 - -1\n");
      ("float negation", "fun f(x) = ~-. x +. ~-. 1.5 +. 0.0 -. x\n");
      ("refset rhs", "fun f(r, c) = r := if c then 1 else 2; r := (r := 3)\n");
      ("cons assoc", "fun f(a, b) = (a :: b) :: [] :: [[1; 2]] :: a :: b :: []\n");
      ("cmp assoc", "fun f(a, b, c) = (a = b) = c && (a < (b < c))\n");
      ("selector index", "fun f() = (@a).(0) + (1).x\n");
      ("seq in args", "fun f() = g((a(); b()), (1, 2))\n");
      ("destructuring let", "fun f(p) = let (a, (b, c)) = p in a + b; c\n");
      ("then-branch match", "fun f(c, x) = if c then (match x with A -> 1 | B -> 2) else 3\n");
      ("nested if in then", "fun f(a, b) = if a then (if b then 1 else 2) else 3\n");
      ("arm with let", "fun f(x) = match x with | A -> let y = 1 in y | B -> 2\n");
      ("region", "fun f() = region (fun () -> let l = [1; 2] in l)\n");
      ("coords", "fun f() = cmd! \"x\"; g(<~, ~1, ^-2>, <1.5, -2, 3>)\n");
      ("types", "type ('a, 'b) e = L of 'a | R of 'b * (int * int) | F of (int -> int)\n\
                 fun f(g: (int, bool) -> int, h: int * int -> int, k: () -> int list, m: mat[float, 2, 3]): ref int = 0\n");
      ("pipe in else", "fun f(c, x) = if c then (x |> g) else (x |> h)\n");
      ("pipe after dangling if", "fun f(c) = if c then g() |> h; (if c then (x |> h))\n");
      ("dangling else", "fun f(a, b) = if a then (if b then x) else y; if a then if b then x else y\n");
      ("dangling if, scans", "fun f(a) = if a then (* c *) x; (* d *) y; (if a then x (* e *)); z\n");
      ("record update", "fun f(p, a) = { p with x = 1 }.x + { (a.(0)) with y = { !p.q with z = 2 }; x = 3 }.y\n");
      ("update in match", "fun f(p) = match { p with x = 1 } with (* a *) | { x = 1 } -> 2 (* b *) | _ -> 3\n");
      ("append and cons", "fun f(a, b) = (a @ b) @ a @ 1 :: (2 :: a @ b) @ b\n");
      ("bit operators", "fun f(a, b) = (a lsl b) lsl a lsl (b land a) + lnot a lor -b * (a + b) lxor 3\n");
      ("begin end", "fun f(a) = begin (* c *) a; begin a end + 1 end; begin end\n");
      ("function", "fun f(g) = g((function 1 | 2 -> 3 | n when n > 2 -> n), 1); (function _ -> 1)\n");
      ("or-pattern comments", "fun f(x) = match x with (* a *) 1 (* b *) | 2 (* c *) -> 3 (* d *) | 4 (* e *) | 5 -> 6 (* f *)\n");
      ("patterns", "fun f(x) = match x with (1 | 2 as a) :: ((3 as b) as c) -> 1 | (a :: b as c) | c :: (_ | []) -> 2\n");
      ("local functions", "fun f(x) =\n  let rec a(x: int): int = (* 1 *) b(x) (* 2 *)\n  (* 3 *) and b(y) = let c() = 1 in c() (* 4 *) in (* 5 *)\n  a(x); let d(x) = x in d(1)\n");
      ("loops", "fun f(r) = while !r > 0; true do (* c *) r := !r - 1 done; for i = !r downto 0 do g(i) (* d *) done\n");
      ("type group", "type 'a t = A of 'a * u (* 1 *)\n\n(* 2 *)\nand u = { x : int; (* 3 *) y : t }\nand v = int * int -> bool\ntype w = v\n");
      ("field call", "fun f(b, x) = b.act(1, (* c *) x).next().(0) + (!b).act(x)(* d *) * -b.act()\n");
      ("empty things", "fun f() = g([||], [], (), h())\n") ]

(* ---- layout and comments ------------------------------------------- *)

let layout () =
  check_fmt "let chain and seq"
    "fun f(x:int):int = let y = x+1 in cmd! \"say a\"; y*2\n"
    "fun f(x: int): int =\n  let y = x + 1 in\n  cmd! \"say a\";\n  y * 2\n";
  check_fmt "match"
    "fun f(l) = match l with [] -> 0 | h::t -> h\n"
    "fun f(l) =\n  match l with\n  | [] -> 0\n  | h :: t -> h\n";
  check_fmt "pipe and list kept"
    "fun f(l) = (l |> head) + [1;2] |> len\n"
    "fun f(l) = (l |> head) + [1; 2] |> len\n";
  check_fmt "long if breaks per branch"
    "fun f(s: int): unit = if s = 0 then cmd! \"fill 2 58 0 10 58 0 minecraft:gray_concrete\" else if s = 1 then cmd! \"say one\" else ()\n"
    "fun f(s: int): unit =\n  if s = 0 then cmd! \"fill 2 58 0 10 58 0 minecraft:gray_concrete\"\n  else if s = 1 then cmd! \"say one\"\n  else ()\n";
  check_fmt "blank lines kept, collapsed"
    "fun a() = 1\n\n\n\nfun b() =\n  cmd! \"x\";\n\n\n  2\nfun c() = 3\n"
    "fun a() = 1\n\nfun b() =\n  cmd! \"x\";\n\n  2\nfun c() = 3\n"

let comments () =
  check_fmt "comment placement"
    "(* header *)\n\n(* doc *)\nfun f(x) = (* lead *)\n  let y = 1 in (* after in *)\n  (* own *)\n  y + x (* tail *)\n(* between *)\nfun g() =\n  match 1 with\n  | 1 -> 0 (* one *)\n  (* two *)\n  | _ -> 2\n"
    "(* header *)\n\n(* doc *)\nfun f(x) = (* lead *)\n  let y = 1 in (* after in *)\n  (* own *)\n  y + x (* tail *)\n(* between *)\nfun g() =\n  match 1 with\n  | 1 -> 0 (* one *)\n  (* two *)\n  | _ -> 2\n";
  check_fmt "comment before else stays on its branch"
    "fun f(x) =\n  if x then\n    1   (* yes *)\n  else\n    2   (* no *)\n"
    "fun f(x) =\n  if x then 1 (* yes *)\n  else 2 (* no *)\n";
  check_fmt "comment inside expression moves, not lost"
    "fun f() = g(1, (* mid *) 2) + 3\n"
    "fun f() =\n  g(\n    1, (* mid *)\n    2\n  ) + 3\n";
  check_fmt "comments in strings are text"
    "fun f() = cmd! \"say (* not a comment *)\" (* real *)\n"
    "fun f() = cmd! \"say (* not a comment *)\" (* real *)\n";
  let src = "fun f() = 1 (* a *) + (* b *) 2 (* c *)\n(* d *)\n" in
  let sort = List.sort compare in
  if sort (Mcfmt.comments_of src) <> sort (Mcfmt.comments_of (fmt src)) then
    Alcotest.fail "comment multiset changed";
  check_verify "comments everywhere" src

let includes () =
  check_fmt "include kept at top level"
    "include \"lib/math.mcaml\"\nfun f() = 1\n\n  include \"x.mcaml\"  \nfun g() = 2\n"
    "include \"lib/math.mcaml\"\nfun f() = 1\n\ninclude \"x.mcaml\"\nfun g() = 2\n";
  match fmt "fun f() =\ninclude \"x.mcaml\"\n  1\n" with
  | exception Mcfmt.Format_error _ -> ()
  | _ -> Alcotest.fail "include inside a definition must be refused"

(* 4a: `pub` is not in the AST; the formatter must keep it. *)
let pub_kept () =
  check_fmt "pub fun kept"
    "(* api *)\npub fun f(x:int):int = x+1\nfun g() = f(1)\npub   fun h() = 2\n"
    "(* api *)\npub fun f(x: int): int = x + 1\nfun g() = f(1)\npub fun h() = 2\n"

let suite =
  [ ("fmt", [
      Alcotest.test_case "pub fun kept" `Quick pub_kept;
      Alcotest.test_case "random AST round trip" `Quick random_roundtrip;
      Alcotest.test_case "precedence traps" `Quick traps;
      Alcotest.test_case "layout" `Quick layout;
      Alcotest.test_case "comments" `Quick comments;
      Alcotest.test_case "include directives" `Quick includes;
    ]) ]
