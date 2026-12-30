(* erase.ml — what typing needed to see and lowering does not.

     (e : t), pattern (p : t)     e, p
     if not c then a else b       if c then b else a
     not (a < b), ..              a >= b, ..
     not (not c)                  c
     not c                        1 - c
     __absurd ()                  0; follows a failed `assert false`

   So `not` costs nothing in a condition or around a comparison. Runs
   between typing and knormal, on types already checked. *)

open Ast

let rec pat (p : pattern) : pattern =
  match p with
  | PAnnot (p, _) -> pat p
  | PWild | PVar _ | PInt _ | PNil -> p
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

let rec expr (e : expr) : expr =
  match e with
  | Annot (e, _) -> expr e
  | If (c, a, b) ->
      (match bare c with
       | App ("__not", [ c ]) -> expr (If (c, b, a))
       | _ -> map_sub expr e)
  | App ("__not", [ c ]) ->
      (match bare c with
       | App ("__not", [ c ]) -> expr c
       | BinOp (op, a, b) when opposite op <> None ->
           BinOp (Option.get (opposite op), expr a, expr b)
       | _ -> BinOp (Sub, Int 1, expr c))
  | App (f, []) when f = Assertion.absurd -> Int 0
  | e -> map_sub ~pat expr e

let def (d : def) : def =
  match d with
  | Fun (n, ps, t, b) -> Fun (n, ps, t, expr b)
  | d -> d
