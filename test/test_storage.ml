(* Storage: which refs and array literals keep a fixed place. Each case
   gives the ones that must be on the heap; every other named one must be
   fixed. A missing name on the heap side would be a miscompile, one too
   many a needless cost. *)

open Ast

(* The program as Short_circuit and Storage get it. *)
let front (src : string) : program =
  Srcloc.reset (); Alpha.reset (); Partial_app.reset (); For_lift.reset ();
  Typing.reset (); Storage.reset ();
  let program =
    Desugar.run (Parser.prog Lexer.read (Lexing.from_string src))
    |> List.map (Alpha.h Alpha.M.empty) in
  Typing.register_types program;
  Typing.register_ground_sigs program;
  List.iter (function
    | Val (x, e) ->
        Typing.register_global_val x
          (TArrStatic (TInt, match strip_loc e with
                             | Array es -> List.length es | _ -> 0))
    | _ -> ()) program;
  let program = For_lift.run (Partial_app.run program) in
  Typing.build_sigs program;
  Typing_program.run ~each:List.iter ~is_loop:For_lift.is_synthetic_name program;
  List.map (function
      | Fun (f, ps, t, b) ->
          Fun (f, List.map (fun (x, t) -> (x, Typing.zonk_default t)) ps,
               Typing.zonk_default t, Erase.expr b)
      | d -> d) program

let place (src : string) : string list * string list =
  let program = Storage.run (Short_circuit.run (front src)) in
  let names = ref (List.filter_map (function Val (x, _) -> Some x | _ -> None) program) in
  let rec go e =
    (match e with
     | Let (x, e1, _) ->
         (match strip_loc e1 with
          | Ref _ | Array _ -> names := x :: !names
          | _ -> ())
     | _ -> ());
    List.iter go (sub_exprs e) in
  List.iter (function Fun (_, _, _, b) -> go b | _ -> ()) program;
  let heap, fixed = List.partition Storage.on_heap !names in
  let user = List.map Srcloc.user_var in
  (List.sort compare (user heap), List.sort compare (user fixed))

let iter = "let rec iter f l = match l with [] -> () | h :: t -> (f h; iter f t)\n"

(* name, source, on the heap, fixed *)
let cases = [
  "direct uses", "let f n = let r = ref n in let a = [| n; 1 |] in\n\
                  r := !r + a.(0); a.(1) <- !r; !r + Array.length a", [], [ "a"; "r" ];
  "loop", "let f n = let s = ref 0 in for i = 0 to n do s := !s + i done; !s",
    [], [ "s" ];
  "nested loops with a ref inside",
    "let f n = let s = ref 0 in\n\
     for i = 0 to n do let k = ref i in for j = 0 to i do k := !k + j done; s := !s + !k done; !s",
    [], [ "k"; "s" ];
  "right of &&, before a recursive call",
    "let rec f n = let r = ref n in n > 0 && (r := !r - 1; f !r)", [], [ "r" ];
  "used after a call right of ||",
    "let rec f n = let r = ref n in let b = n = 0 || f (n - 1) in b && !r > 0",
    [ "r" ], [];
  "local function", "let f n = let r = ref n in let g x = r := !r + x in g 1; g 2; !r",
    [], [ "r" ];
  "lambda passed down", iter ^ "let f () = let r = ref 0 in iter (fun x -> r := !r + x) [1; 2]; !r",
    [], [ "r" ];
  "lambda passed down from a called function",
    iter ^ "let sum l = let r = ref 0 in iter (fun x -> r := !r + x) l; !r\n\
            let f () = sum [1] + sum [2]", [], [ "r" ];
  "lambda passed down that calls the function again",
    iter ^ "let rec sum n = let r = ref n in\n\
            iter (fun x -> r := !r + (if n > 0 then sum (n - 1) else x)) [1]; !r",
    [ "r" ], [];
  "alias", "let f () = let r = ref 0 in let s = r in s := 1; !r", [ "r" ], [];
  "argument", "let g r = r := 1\nlet f () = let r = ref 0 in g r; !r", [ "r" ], [];
  "returned closure", "let f () = let r = ref 0 in fun x -> (r := !r + x; !r)\n\
                       let g () = let h = f () in h 1", [ "r" ], [];
  "nothing calls it", "let f () = let r = ref 0 in fun x -> (r := !r + x; !r)",
    [], [ "r" ];
  "closure stored in data", "let g () = let r = ref 0 in [ (fun x -> r := x) ]\nlet f () = let l = g () in 1",
    [ "r" ], [];
  "closure captured by a returned closure",
    "let g n = let r = ref n in let bump = fun x -> r := !r + x in fun y -> (bump y; y)\n\
     let f () = (g 1) 2", [ "r" ], [];
  "closure returned through another function",
    "let id x = x\nlet g n = let r = ref n in id (fun x -> (r := !r + x; !r))\n\
     let f () = (g 1) 2", [ "r" ], [];
  "recursion, used after", "let rec f n = let r = ref n in let k = (if n > 0 then f (n - 1) else 0) in !r + k",
    [ "r" ], [];
  "recursion, not used after",
    "let rec f n = let r = ref n in r := !r * 2; let k = !r in if n > 0 then f (n - 1) + k else k",
    [], [ "r" ];
  "recursion before the binding",
    "let rec f n = let k = (if n > 0 then f (n - 1) else 0) in let r = ref n in r := !r + k; !r",
    [], [ "r" ];
  "tail recursion", "let rec f n = let r = ref n in r := !r - 1; if n > 0 then f !r else 0",
    [], [ "r" ];
  "mutual recursion",
    "let rec f n = let r = ref n in let k = (if n > 0 then g (n - 1) else 0) in !r + k\n\
     and g n = f n", [ "r" ], [];
  "recursion through an unknown function",
    "let rec f h n = let r = ref n in (if n > 0 then h (n - 1)); !r\n\
     let g () = f (fun k -> let _ = f (fun _ -> ()) k in ()) 2", [ "r" ], [];
  "recursion through cmd!",
    "let f () = let r = ref 1 in cmd! \"function mcaml:f\"; !r\nlet g () = f ()",
    [ "r" ], [];
  "recursion through a loop",
    "let rec f n = let a = [| 0 |] in for i = 0 to n do a.(0) <- a.(0) + f (i - 1) done; a.(0)",
    [ "a" ], [];
  "constant array nobody writes",
    "let rec f n = let a = [| 1; 2 |] in if n > 0 then f (n - 1) + a.(1) else a.(0)",
    [], [ "a" ];
  "constant array written to",
    "let rec f n = let a = [| 1; 2 |] in a.(0) <- n; if n > 0 then f (n - 1) + a.(0) else 0",
    [ "a" ], [];
  "array for a specialized parameter",
    "let g (p : arr[int, 2]) = p.(0)\nlet f () = let a = [| 1; 2 |] in g a", [], [ "a" ];
  "array for a parameter used as a value",
    "let g (p : arr[int, 2]) = let q = p in q.(0)\n\
     let f () = let a = [| 1; 2 |] in let b = [| 3; 4 |] in g a + b.(0)", [ "a" ], [ "b" ];
  "arrays sharing a parameter",
    "let g (p : arr[int, 2]) = p.(0)\n\
     let f () = let a = [| 1; 2 |] in let b = [| 3; 4 |] in let c = b in g a + g b",
    [ "a"; "b" ], [];
  "matrix row", "let f () = let m = [| [| 1 |]; [| 2 |] |] in let r = m.(0) in r.(0)",
    [ "m" ], [];
  "matrix elements", "let f () = let m = [| [| 1 |]; [| 2 |] |] in m.(0).(0) + Array.length m.(1)",
    [], [ "m" ];
  "top-level arrays", "let a = [| 1 |]\nlet b = [| 1 |]\nlet f () = let c = a in c.(0) + b.(0)",
    [ "a" ], [ "b" ];
]

let check (_, src, heap, fixed) () =
  let h, f = place src in
  Alcotest.(check (list string)) "on the heap" heap h;
  Alcotest.(check (list string)) "fixed" fixed f

let suite =
  [ ("storage",
     List.map (fun ((name, _, _, _) as c) ->
       Alcotest.test_case name `Quick (check c)) cases) ]
