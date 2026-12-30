(* mcamlfmt (Mcfmt) pins: precedence-correct printing (a random-AST
   round trip plus hand-picked parse traps), surface forms recovered
   from the source (pipes, unary minus, destructuring let, list
   literals), comment re-attachment, include directives, idempotence.
   The corpus-wide gate (every repo .mcaml, including compiled-output
   identity) is tools/verify_fmt.py, run by verify_canary.py. *)

open Ast

let parse (src : string) : Ast.program =
  List.map Ast.strip_positions_def (Parser.prog Lexer.read (Lexing.from_string src))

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
  pick [ TInt; TBool; TFloat; TUnit; TAdt ("string", []); TList (TAdt ("char", [])); TFun ([ TInt ], TBool); TFun ([], TInt);
         TFun ([ TInt; TBool ], TInt); TFun ([ TFun ([ TInt ], TInt) ], TInt);
         TTuple [ TInt; TBool ]; TAdt ("t", []); TAdt ("option", [ TInt ]);
         TAdt ("either", [ TInt; TBool ]); TList TInt; TList TFloat;
         TArrStatic (TFloat, 3); TMat (TInt, 2, 2); TRef TInt; TRef (TList TInt); TArray TInt;
         TFun ([ TTuple [ TInt; TInt ] ], TInt) ]

let gen_param () =
  (pick [ "x"; "y1"; "acc" ],
   if chance 3 then TVar (ref None) else gen_typ ())

let rec gen_pat d =
  if d = 0 then pick [ PWild; PVar "p"; PInt 3; PInt (-2); PCtor ("A", []); PNil;
                       PStr ""; PStr "a \"b\"\n"; PChar 97; PChar 39; PChar 10 ]
  else
    match Random.State.int rnd 12 with
    | 11 -> PCtor (list_ctor, List.init (1 + Random.State.int rnd 3)
                                (fun _ -> gen_pat (d - 1)))
    | 8 -> PAnnot (gen_pat (d - 1), gen_typ ())
    | 9 -> PAnnot (PWild, TUnit)
    | 10 -> let f = "f" in PRecord [ (f, PVar f); ("_", PWild) ]
    | 0 -> PCtor ("B", [ gen_pat (d - 1) ])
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
         Selector "@a"; Selector "@e[type=cow]"; Str "s\tq"; Str "";
         Str "back\\slash \"q\" 'c' (* no comment *) \xc3\xa9 $(x) \001";
         Char 97; Char 39; Char 34; Char 92; Char 0; Char 233; Char 255;
         Var "String.length"; Var "print_endline"; Var "Printf.printf";
         Coord (Abs 1.0, Rel None, Local (Some (-2.5)));
         Coord (Rel (Some 3.0), Abs (-4.0), Local None) ]

let binops = [ Add; Sub; Mult; Div; Mod; FAdd; FSub; FMult; FDiv; Eq; Neq; Lt;
               Leq; Gt; Geq; And; Or ]

let rec gen d =
  if d = 0 || chance 4 then atom ()
  else
    let g () = gen (d - 1) in
    match Random.State.int rnd 51 with
    | 50 -> Sugar (Concat (g (), g ()))
    | 48 -> App ("String.get", [ g (); g () ])
    | 49 -> Apply (Var "Printf.sprintf", [ Str "%d %s%%\n"; g (); g () ])
    | 44 | 45 -> Sugar (Operator (fst (pick Desugar.operators)))
    | 46 -> LetFun (true, List.init (1 + Random.State.int rnd 2)
                            (fun _ -> gen_value g), g ())
    | 36 -> Annot (g (), gen_typ ())
    | 37 -> Sugar (AppRight (g (), g ()))
    | 38 -> Sugar (Assert (Srcloc.none, g ()))
    | 39 | 40 ->
        LetAnd (List.init (2 + Random.State.int rnd 2) (fun _ ->
          if chance 3 then BFun (gen_local g) else BPat (gen_pat 2, g ())), g ())
    | 41 -> Let ("a", Annot (g (), gen_typ ()), g ())
    | 42 -> let f = "f" in Record [ (f, Var f); ("g", g ()) ]
    | 43 -> let f = "f" in Sugar (Update (g (), [ (f, Var f) ]))
    | 0 | 1 -> BinOp (pick binops, g (), g ())
    | 2 -> BinOp (Sub, Int 0, g ())
    | 3 -> Let (pick [ "a"; "b" ], g (), g ())
    | 4 -> If (g (), g (), g ())
    | 5 -> Apply (pick [ Var "f"; Var "Some"; g () ],
                  List.init (1 + Random.State.int rnd 3) (fun _ -> g ()))
    | 6 -> Seq (g (), g ())
    | 7 -> Array (List.init (Random.State.int rnd 3) (fun _ -> g ()))
    | 8 -> Index1 (g (), g ())
    | 9 -> Index1 (Index1 (g (), g ()), g ())
    | 10 -> RefSet (g (), g ())
    | 47 -> FieldSet (g (), "f", g ())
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
                                  Apply (Var "f", [ g () ]) ], [ ("f", g ()) ]))
    | 28 -> Sugar (Function (List.init (1 + Random.State.int rnd 3)
                               (fun _ -> gen_arm g)))
    | 29 -> Sugar (Append (g (), g ()))
    | 30 | 31 ->
        Sugar (Bit (pick [ Land; Lor; Lxor; Lsl; Lsr; Asr ], g (), g ()))
    | 32 -> Sugar (Lnot (g ()))
    | 35 -> Sugar (Pipe (g (), g ()))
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

(* `rec f = fun ..`, `let f : t = function ..` *)
and gen_value g =
  (pick [ "go"; "aux" ], [ (value_param, TUnit) ],
   (if chance 2 then TVar (ref None) else gen_typ ()),
   if chance 2 then
     Lambda (List.init (1 + Random.State.int rnd 2) (fun _ -> gen_param ()), g ())
   else Sugar (Function (List.init (1 + Random.State.int rnd 3)
                           (fun _ -> gen_arm g))))

let gen_type_def () =
  match Random.State.int rnd 3 with
  | 0 -> TypeAlias ("s", pick [ []; [ "a" ]; [ "a"; "b" ] ], gen_typ ())
  | 1 -> TypeDecl ("t", [ "a" ], [ ("A", []); ("B", [ TInt; TParam "a" ]) ])
  | _ -> RecordDecl ("r", pick [ []; [ "a" ]; [ "a"; "b" ] ], [ ("f", TInt); ("g", TList TInt) ])

(* What the parser makes of `let v = e`. *)
let value e =
  let rec is_fun = function
    | Lambda _ | Sugar (Function _) -> true
    | Annot (e, _) -> is_fun e
    | _ -> false in
  if not (is_fun e) then Val ("v", e)
  else
    let t, e = match e with
      | Annot (e, t) -> (t, e) | e -> (TVar (ref None), e) in
    Fun ("v", [ (value_param, TUnit) ], t, e)

let gen_def () =
  match Random.State.int rnd 11 with
  | 10 -> let (n, ps, t, b) = gen_value (fun () -> gen 3) in Fun (n, ps, t, b)
  | 8 -> Do (pick [ PWild; PAnnot (PWild, TUnit); PAnnot (PWild, TInt) ], gen 4)
  | 9 -> value (Annot (gen 3, gen_typ ()))
  | 6 -> gen_type_def ()
  | 7 -> TypeRec (List.init (2 + Random.State.int rnd 2) (fun _ -> gen_type_def ()))
  | 0 -> value (gen 4)
  | 1 -> TypeDecl ("t", pick [ []; [ "a" ]; [ "a"; "b" ] ],
                   [ ("A", []); ("B", [ TInt; TTuple [ TInt; TBool ] ]);
                     ("C", [ TParam "a"; TFun ([ TInt ], TInt) ]) ])
  | 2 -> RecordDecl ("r", pick [ []; [ "a" ] ], [ ("f", TInt); ("g", TParam "a") ])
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
    [ ("else swallows binop", "let f c = (if c then 1 else 2) + 3\n");
      ("let body swallows seq", "let f () = (let x = 1 in x); g ()\n");
      ("match in non-last arm", "let f x y = match x with | A -> (match y with | B -> 1 | C -> 2) | D -> 3\n");
      ("lambda before seq", "let f () = (fun () -> 1); 2\n");
      ("match before seq", "let f x = (match x with A -> 1); 2\n");
      ("pipe after if", "let f c = (if c then 1 else 2) |> g\n");
      ("pipe chain", "let f x = h (x |> g) 1 2\n");
      ("prefix vs postfix", "let f r a = (!r).(0) + !(a.(1)) + (-x).(2) + -a.(3)\n");
      ("unary minus literal", "let f x = 0 - 5 + -5 + -(5) + (0 - x) + -x + 0 - -1\n");
      ("float negation", "let f x = ~-. x +. ~-. 1.5 +. 0.0 -. x\n");
      ("refset rhs", "let f r c = r := if c then 1 else 2; r := (r := 3)\n");
      ("cons assoc", "let f a b = (a :: b) :: [] :: [[1; 2]] :: a :: b :: []\n");
      ("cmp assoc", "let f a b c = (a = b) = c && (a < (b < c))\n");
      ("selector index", "let f () = (@a).(0) + (1).x\n");
      ("seq in args", "let f () = g (a (); b ()) (1, 2)\n");
      ("destructuring let", "let f p = let (a, (b, c)) = p in a + b; c\n");
      ("then-branch match", "let f c x = if c then (match x with A -> 1 | B -> 2) else 3\n");
      ("nested if in then", "let f a b = if a then (if b then 1 else 2) else 3\n");
      ("arm with let", "let f x = match x with | A -> let y = 1 in y | B -> 2\n");
      ("region", "let f () = region (fun () -> let l = [1; 2] in l)\n");
      ("coords", "let f () = cmd! \"x\"; g (<~, ~1, ^-2>) (<1.5, -2, 3>)\n");
      ("types", "type ('a, 'b) e = L of 'a | R of 'b * (int * int) | F of (int -> int)\n\
                 let f (g : int -> bool -> int) (h : int * int -> int) (k : unit -> int list) (m : mat[float, 2, 3]) : int ref = 0\n");
      ("pipe in else", "let f c x = if c then (x |> g) else (x |> h)\n");
      ("pipe after dangling if", "let f c = if c then g () |> h; (if c then (x |> h))\n");
      ("dangling else", "let f a b = if a then (if b then x) else y; if a then if b then x else y\n");
      ("dangling if, scans", "let f a = if a then (* c *) x; (* d *) y; (if a then x (* e *)); z\n");
      ("record update", "let f p a = { p with x = 1 }.x + { (a.(0)) with y = { !(p.q) with z = 2 }; x = 3 }.y\n");
      ("update in match", "let f p = match { p with x = 1 } with (* a *) | { x = 1 } -> 2 (* b *) | _ -> 3\n");
      ("append and cons", "let f a b = (a @ b) @ a @ 1 :: (2 :: a @ b) @ b\n");
      ("bit operators", "let f a b = (a lsl b) lsl a lsl (b land a) + lnot a lor -b * (a + b) lxor 3\n");
      ("begin end", "let f a = begin (* c *) a; begin a end + 1 end; begin end\n");
      ("function", "let f g = g (function 1 | 2 -> 3 | n when n > 2 -> n) 1; (function _ -> 1)\n");
      ("or-pattern comments", "let f x = match x with (* a *) 1 (* b *) | 2 (* c *) -> 3 (* d *) | 4 (* e *) | 5 -> 6 (* f *)\n");
      ("patterns", "let f x = match x with (1 | 2 as a) :: ((3 as b) as c) -> 1 | (a :: b as c) | c :: (_ | []) -> 2\n");
      ("local functions", "let f x =\n  let rec a (x : int) : int = (* 1 *) b x (* 2 *)\n  (* 3 *) and b y = let c () = 1 in c () (* 4 *) in (* 5 *)\n  a x; let d x = x in d 1\n");
      ("loops", "let f r = while !r > 0; true do (* c *) r := !r - 1 done; for i = !r downto 0 do g i (* d *) done\n");
      ("type group", "type 'a t = A of 'a * u (* 1 *)\n\n(* 2 *)\nand u = { x : int; (* 3 *) y : t }\nand v = int * int -> bool\ntype w = v\n");
      ("field call", "let f b x = ((b.act 1 (* c *) x).next ()).(0) + (!b).act x(* d *) * -b.act ()\n");
      ("let patterns", "let f p q = let a, (b : int), _ as c = p in let { x; y = (z, _); _ } = q in let () : unit = g () in let _ = 1 in let C (d, e) = q in let (D 3 | E) = q in let F = q in let h :: _ = p in let (i as j) = 1, 2 in a\n");
      ("let and", "let f x = (* 1 *) let a = 1 (* 2 *) and b, c = x, 2 (* 3 *) and (* 4 *) g y : int = y + a and () = () (* 5 *) in (* 6 *) a + b; (let a = 1 and b = 2 in a); b\n");
      ("annotations", "let f x = ((* 1 *) x + 1 (* 2 *) : int (* 3 *)) + (fun y -> y : int -> int) (2 : int); (x; y : bool); let z : int * int = (1, 2 : int * int) in let w = (z : int) in w\n");
      ("@@ and |>", "let f g x = g @@ g 1 @@ x + 1; (g @@ x) @ y; (g @@ fun y -> y) + 1; g @@ (fun y -> y); 2; x |> g @@ 1 |> h; x |> (fun y -> y) |> function _ -> 1\n");
      ("both spellings", "let f a b = a <> b (* 1 *) && a != b || a mod b * 3 % 2 = (a <> b) mod (a % b)\n");
      ("not and assert", "let f a b = assert (not a && not (a <> b)); assert a; assert false; (assert (a) : unit); g (assert a) not\n");
      ("puns", "let f { x; y = y; _ } r = { x; y = y } = { r with x; (* a *) z = z } && { x = x; } = { (g x) with x }\n");
      ("trailing semicolons", "type t = { a : int; b : int; }\nlet f x = begin x; [1; 2; (* a *)]; [| 1; |]; (x; y;) (* b *); end\n");
      ("tuples without parentheses", "let f a b = let c, d = b, a in let e = c, (* 1 *) d in match a, (* 2 *) b with | 0, _ -> 1 | c, d as e when c > d -> 2\nlet g x = x, 1\n");
      ("top-level statements", "(* a *) let () = f () (* b *)\nlet _ = 1, 2\n(* c *)\nlet a = [| 1 |] (* d *) and b : arr[int, 1] = [| 2 |]\n\nand h x = (* e *) x\n");
      ("open constructs after an operator", "let f x c l = 1 + match x with 0 -> 1 | _ -> 2\nlet g x c l = (x |> fun a -> a) + (1 + (match x with _ -> 2)) * 3; 1 :: if c then l else []\nlet h c = - if c then 1 else 2 + 3; c && not c || let d = c in d\n");
      ("list patterns", "let f l = match l with [a; (* 1 *) 1 | 2; _ as b;] -> 0 | [[x]; []] | [(x, _)] | Some [x] -> 1 | (a :: b :: []) -> 2\nlet g p = let [a; b] = p in a\n");
      ("mutable fields and refs", "type 'a t = { mutable a : 'a; b : int list ref; mutable c : 'a array ref }\nlet f r = r.a <- (r.b := [1]; 2); (r.c).a.(0) <- r.a; !(r.b); (!r).a <- 1; r.a.a <- (r.a <- 3)\n");
      ("ref operators as functions", "let f r = ( ! ) r; ( := ) r 1; g (!) (:=)\n");
      ("operators as functions", "let f a = ( + ) 1 2 + (mod) a 3 |> ( * ) 2; g (-) (<>) (!=) ( *. ) (~-.) (@) (lnot) (lsl) (&&); (( + )); ( - ) (- a) (-1)\n");
      ("let f = fun", "let f = (* 1 *) fun x (* 2 *) -> x (* 3 *)\nlet rec g : int -> int = (* 4 *) function 0 -> 1 | (* 5 *) n -> (* 6 *) g n\nand h = function _ -> 1\npub let i = (fun x -> x : int -> int)\nlet j x = let rec k : int -> int = fun x -> k x and l = function 0 -> 1 in (* 7 *) k x\nlet m = function _ -> 1 and n = fun (a, b) () -> a\n");
      ("nested comments", "(* a (* b *) \"*)\" '\"' c *) let f x = x (* (* *) *)\n");
      ("array stores", "let f a b g = a.(0) <- (* 1 *) 1 + b.(g @@ 2).(3); (a.(0) <- 1) |> g; a.(1) <- 3 |> g; a.(2) <- g @@ if b then 1 else 2; if b then a.(0) <- 1; a.(1) <- (fun x -> x); a.(1) <- fun x -> x\n");
      ("arrays with records and annotations", "let f u (a : 'a array) = u.x.a.(1) <- (u.x.a : int list array).(0 (* i *)); let { xs; _ } = { u with xs = a; } in (g xs).(1).y.(2) <- { u with xs }; - a.(0) + (!a).(1) + !a.(1)\n");
      ("empty things", "let f () = g [||] [] () (h ())\n") ]

(* ---- layout and comments ------------------------------------------- *)

let layout () =
  check_fmt "let chain and seq"
    "let f (x :int) :int = let y = x+1 in cmd! \"say a\"; y*2\n"
    "let f (x : int) : int =\n  let y = x + 1 in\n  cmd! \"say a\";\n  y * 2\n";
  check_fmt "match"
    "let f l = match l with [] -> 0 | h::t -> h\n"
    "let f l =\n  match l with\n  | [] -> 0\n  | h :: t -> h\n";
  check_fmt "pipe and list kept"
    "let f l = (l |> head) + [1;2] |> len\n"
    "let f l = (l |> head) + [1; 2] |> len\n";
  check_fmt "long if breaks per branch"
    "let f (s : int) : unit = if s = 0 then cmd! \"fill 2 58 0 10 58 0 minecraft:gray_concrete\" else if s = 1 then cmd! \"say one\" else ()\n"
    "let f (s : int) : unit =\n  if s = 0 then cmd! \"fill 2 58 0 10 58 0 minecraft:gray_concrete\"\n  else if s = 1 then cmd! \"say one\"\n  else ()\n";
  check_fmt "blank lines kept, collapsed"
    "let a () = 1\n\n\n\nlet b () =\n  cmd! \"x\";\n\n\n  2\nlet c () = 3\n"
    "let a () = 1\n\nlet b () =\n  cmd! \"x\";\n\n  2\nlet c () = 3\n"

let everyday () =
  check_fmt "spellings and short forms kept"
    "let f a b = a<>b && a != b && a mod b = a%b && not a\nlet g x y={x;y}\nlet h {x; _} = { x with y=y }\n"
    "let f a b = a <> b && a != b && a mod b = a % b && not a\nlet g x y = { x; y }\nlet h { x; _ } = { x with y = y }\n";
  check_fmt "let and"
    "let f () = let a=1 and b : int=2 in let g x=x and () = h () in g a+b\nlet a = [|1|]\nand b = [|2|]\n"
    "let f () =\n  let a = 1\n  and b : int = 2 in\n  let g x = x\n  and () = h () in\n  g a + b\nlet a = [| 1 |]\nand b = [| 2 |]\n";
  check_fmt "a function after @@"
    "let f g = g @@ fun x->x+1\nlet () = f  @@ 3\n"
    "let f g = g @@ fun x -> x + 1\nlet () = f @@ 3\n"

let values () =
  check_fmt "let f = fun and function"
    "let f=fun x->x\nlet rec size = function Leaf -> 0 | Node l->1+size l\nlet g l = let rec go : int -> int = function 0->1 | n->go n in go l\n"
    "let f = fun x -> x\nlet rec size = function\n  | Leaf -> 0\n  | Node l -> 1 + size l\nlet g l =\n  let rec go : int -> int = function\n    | 0 -> 1\n    | n -> go n\n  in\n  go l\n";
  check_fmt "list patterns and operators"
    "let f l = match l with [ a;b ]->(+) a b | a::[]->(mod) a 2\n"
    "let f l =\n  match l with\n  | [a; b] -> ( + ) a b\n  | a :: [] -> ( mod ) a 2\n"

let comments () =
  check_fmt "comment placement"
    "(* header *)\n\n(* doc *)\nlet f x = (* lead *)\n  let y = 1 in (* after in *)\n  (* own *)\n  y + x (* tail *)\n(* between *)\nlet g () =\n  match 1 with\n  | 1 -> 0 (* one *)\n  (* two *)\n  | _ -> 2\n"
    "(* header *)\n\n(* doc *)\nlet f x = (* lead *)\n  let y = 1 in (* after in *)\n  (* own *)\n  y + x (* tail *)\n(* between *)\nlet g () =\n  match 1 with\n  | 1 -> 0 (* one *)\n  (* two *)\n  | _ -> 2\n";
  check_fmt "comment before else stays on its branch"
    "let f x =\n  if x then\n    1   (* yes *)\n  else\n    2   (* no *)\n"
    "let f x =\n  if x then 1 (* yes *)\n  else 2 (* no *)\n";
  check_fmt "comment inside expression moves, not lost"
    "let f () = g 1 (* mid *) 2 + 3\n"
    "let f () = g 1 2 + 3 (* mid *)\n";
  check_fmt "comments in strings are text"
    "let f () = cmd! \"say (* not a comment *)\" (* real *)\n"
    "let f () = cmd! \"say (* not a comment *)\" (* real *)\n";
  let src = "let f () = 1 (* a *) + (* b *) 2 (* c *)\n(* d *)\n" in
  let sort = List.sort compare in
  if sort (Mcfmt.comments_of src) <> sort (Mcfmt.comments_of (fmt src)) then
    Alcotest.fail "comment multiset changed";
  check_verify "comments everywhere" src

let includes () =
  check_fmt "include kept at top level"
    "include \"lib/math.mcaml\"\nlet f () = 1\n\n  include \"x.mcaml\"  \nlet g () = 2\n"
    "include \"lib/math.mcaml\"\nlet f () = 1\n\ninclude \"x.mcaml\"\nlet g () = 2\n";
  match fmt "let f () =\ninclude \"x.mcaml\"\n  1\n" with
  | exception Mcfmt.Format_error _ -> ()
  | _ -> Alcotest.fail "include inside a definition must be refused"

(* 4a: `pub` is not in the AST; the formatter must keep it. *)
let pub_kept () =
  check_fmt "pub let kept"
    "(* api *)\npub let f (x :int) :int = x+1\nlet g () = f 1\npub   let h () = 2\n"
    "(* api *)\npub let f (x : int) : int = x + 1\nlet g () = f 1\npub let h () = 2\n"

let suite =
  [ ("fmt", [
      Alcotest.test_case "pub let kept" `Quick pub_kept;
      Alcotest.test_case "random AST round trip" `Quick random_roundtrip;
      Alcotest.test_case "precedence traps" `Quick traps;
      Alcotest.test_case "layout" `Quick layout;
      Alcotest.test_case "everyday forms" `Quick everyday;
      Alcotest.test_case "functions as values" `Quick values;
      Alcotest.test_case "comments" `Quick comments;
      Alcotest.test_case "include directives" `Quick includes;
    ]) ]
