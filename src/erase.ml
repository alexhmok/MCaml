(* erase.ml — what typing needed to see and lowering does not.

     (e : t), pattern (p : t)     e, p
     if not c then a else b       if c then b else a
     not (a < b), ..              a >= b, ..
     not (not c)                  c
     not c                        1 - c
     'a', Char.code c             the code, c
     a = b, on strings            String.equal (a, b); `<>` String.differ (a, b)
     a < b, .. on strings         String.compare (a, b) < 0, ..
     compare a b                  the same, or (a > b) - (a < b)
     __absurd ()                  0; follows a failed `assert false`

   So `not` costs nothing in a condition or around a comparison. Runs
   between typing and knormal, on types already checked. *)

open Ast

let rec pat (p : pattern) : pattern =
  match p with
  | PAnnot (p, _) -> pat p
  | PWild | PVar _ | PInt _ | PStr _ | PNil -> p
  | PChar c -> PInt c
  | PCtor (c, ps) -> PCtor (c, List.map pat ps)
  | PTuple ps -> PTuple (List.map pat ps)
  | PRecord fs -> PRecord (List.map (fun (f, p) -> (f, pat p)) fs)
  | PCons (a, b) -> PCons (pat a, pat b)
  | POr ps -> POr (List.map pat ps)
  | PAs (p, x) -> PAs (pat p, x)

let opposite = function
  | Eq -> Some Neq | Neq -> Some Eq
  | Lt -> Some Geq | Geq -> Some Lt
  | Gt -> Some Leq | Leq -> Some Gt
  | _ -> None

let rec bare e =
  match e with Loc (_, e) | Annot (e, _) -> bare e | e -> e

let temps = ref 0

let is_string = function
  | Annot (_, t) -> Typing_unify.resolve t = TString   (* Partial_app.compared *)
  | _ -> false

let rec expr (e : expr) : expr =
  match e with
  | Annot (e, _) -> expr e
  | Char c -> Int c
  | App ("Char.code", [ c ]) -> expr c
  | BinOp (op, a, b) when opposite op <> None -> compared op a b
  | App ("Stdlib.compare", [ a; b ]) when is_string a ->
      App ("String.compare", [ expr a; expr b ])
  | App ("Stdlib.compare", [ a; b ]) ->
      incr temps;
      let x = Printf.sprintf "__cmp%d_a" !temps
      and y = Printf.sprintf "__cmp%d_b" !temps in
      Let (x, expr a, Let (y, expr b,
        BinOp (Sub, BinOp (Gt, Var x, Var y), BinOp (Lt, Var x, Var y))))
  | If (c, a, b) ->
      (match bare c with
       | App ("__not", [ c ]) -> expr (If (c, b, a))
       | _ -> map_sub expr e)
  | App ("__not", [ c ]) ->
      (match bare c with
       | App ("__not", [ c ]) -> expr c
       | BinOp (op, a, b) when opposite op <> None ->
           compared (Option.get (opposite op)) a b
       | _ -> BinOp (Sub, Int 1, expr c))
  | App (f, []) when f = Assertion.absurd -> Int 0
  | e -> map_sub ~pat expr e

and compared op a b =
  let s = is_string a in
  let a = expr a and b = expr b in
  if not s then BinOp (op, a, b)
  else
    match op with
    | Eq -> App ("String.equal", [ a; b ])
    | Neq -> App ("String.differ", [ a; b ])
    | op -> BinOp (op, App ("String.compare", [ a; b ]), Int 0)

let def (d : def) : def =
  match d with
  | Fun (n, ps, t, b) -> Fun (n, ps, t, expr b)
  | d -> d
