(* short_circuit.ml — `a && b`, where running b may stop the program or
   print, becomes `if a then b else false`, and `||` likewise.

   Elsewhere both sides are computed (a scoreboard minimum or maximum),
   which nothing can tell apart but a `cmd!` or a store in b. Here it can:
   `i < String.length s && s.[i] = 'x'` must not look at s.[i] once i is
   at the end.

   b may do so if it holds such an operation (builtins.ml) or calls a
   function that may, by name, or any function whose name is a parameter's
   or another value's. A program with no such operation is not changed.
   Runs at the end of partial_app.ml: names are unique, calls are App. *)
open Ast
module S = Set.Make (String)

let acts f =
  let b = Builtins.base f in
  List.mem_assoc b Builtins.failing
  || b = Builtins.print_format || b = "Stdlib.flush"
  || String.starts_with ~prefix:"Stdlib.print_" b

let run (program : program) : program =
  (* functions by name, and every other name that can hold one *)
  let bodies = Hashtbl.create 64 and values = Hashtbl.create 64 in
  let value x = Hashtbl.replace values x () in
  let rec collect e =
    (match e with
     | LetFun (_, fs, _) ->
         List.iter (fun (f, ps, _, b) ->
           Hashtbl.replace bodies f b;
           List.iter (fun (p, _) -> value p) ps) fs
     | Let (x, e1, _) ->
         let rec lambda = function
           | Loc (_, e) | Annot (e, _) -> lambda e
           | Lambda (_, b) -> Some b
           | _ -> None in
         (match lambda e1 with
          | Some b -> Hashtbl.replace bodies x b
          | None -> value x)
     | Lambda (ps, _) -> List.iter (fun (p, _) -> value p) ps
     | Match (_, arms) ->
         List.iter (fun (p, _) -> List.iter value (pattern_binders p)) arms
     | _ -> ());
    List.iter collect (sub_exprs e) in
  List.iter (function
    | Fun (f, ps, _, b) ->
        Hashtbl.replace bodies f b;
        List.iter (fun (p, _) -> value p) ps;
        collect b
    | _ -> ()) program;
  let rec may acting e =
    (match e with
     | App (f, _) | Var f when acts f -> true
     | App (f, _) | Var f when S.mem f acting -> true
     | App (f, _) -> Hashtbl.mem values f && not (Hashtbl.mem bodies f)
     | Apply (_, _) -> true
     | _ -> false)
    || List.exists (may acting) (sub_exprs e) in
  let rec direct e =
    (match e with App (f, _) | Var f -> acts f | _ -> false)
    || List.exists direct (sub_exprs e) in
  if not (Hashtbl.fold (fun _ b any -> any || direct b) bodies false)
  then program
  else begin
    let rec grow acting =
      let more = Hashtbl.fold (fun f b acc ->
        if not (S.mem f acting) && may acting b then S.add f acc else acc)
        bodies acting in
      if S.equal more acting then acting else grow more in
    let acting = grow S.empty in
    let rec go e =
      match map_sub go e with
      | BinOp (And, a, b) when may acting b -> If (a, b, Bool false)
      | BinOp (Or, a, b) when may acting b -> If (a, Bool true, b)
      | e -> e in
    List.map (function
      | Fun (f, ps, t, b) -> Fun (f, ps, t, go b)
      | d -> d) program
  end
