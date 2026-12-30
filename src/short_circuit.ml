(* short_circuit.ml — `a && b` becomes `if a then b else false`, and
   `a || b` becomes `if a then true else b`, so that b runs only if it
   decides the result, as in OCaml.

   If nothing can tell whether b ran, both sides may be computed and
   combined with a scoreboard minimum or maximum, which is what is left of
   an And or Or after this pass. That needs a b that has no effect, always
   ends and cannot stop the program: [size] knows only constants, variables,
   arithmetic, comparisons, reads of refs, fields, arrays and strings, and
   calls of the program's own functions made of these. Anything else, and
   whatever this pass has made an `if`, counts as telling.

   Such a b is the cheaper one to compute always. Skipping its commands
   saves little, because Minecraft charges 1 for a skipped command too, and
   the test in front of each costs 1 more when they run. Measured with one
   to four reads of the heap: 1 to 4 commands less when skipped, 4 to 12
   more when not. A call is different, being one command to skip, unless the
   function is small enough to be inlined: hence [limit].

   Runs on the typed program with annotations erased, before any function is
   inlined, so no optimization setting has a say. A call on the right of an
   `&&` or `||` that is itself in tail position is a tail call from here on. *)
open Ast

(* The largest function, in operations, that is called in any case. About
   what fits the inliner's limit of 30 instructions. *)
let limit = 20

let run (program : program) : program =
  let funs = Hashtbl.create 64 and sizes = Hashtbl.create 64 in
  List.iter (function
    | Fun (f, _, _, b) -> Hashtbl.replace funs f b
    | _ -> ()) program;
  (* The number of operations in [e]; None if it may do more than read. *)
  let rec size e : int option =
    let all es =
      List.fold_left (fun n e ->
        Option.bind n (fun n -> Option.map (( + ) n) (size e))) (Some 1) es in
    match e with
    | Loc (_, e) -> size e
    | Int _ | Float _ | Bool _ | Char _ | Str _ | Var _ | Unit | Nil -> Some 0
    | BinOp _ | Let _ | Deref _ | Field _ | Index1 _ -> all (sub_exprs e)
    | App (( "is_nil" | "to_float" | "to_int" | "raw_of_float" | "float_of_raw"
           | "head" | "tail" | "Array.get" | "Array.length" | "String.length"
           | "String.equal" | "String.differ" | "String.compare" ), args) ->
        all args
    | App (f, args) ->
        (match fun_size f, all args with
         | Some n, Some k when n <= limit -> Some (n + k)
         | _ -> None)
    | _ -> None
  and fun_size f =
    match Hashtbl.find_opt sizes f, Hashtbl.find_opt funs f with
    | Some n, _ -> n
    | None, None -> None                  (* a function value *)
    | None, Some body ->
        Hashtbl.replace sizes f None;     (* what a recursive call finds *)
        let n = size body in
        Hashtbl.replace sizes f n;
        n in
  let rec go e =
    match map_sub go e with
    | BinOp (And, a, b) when size b = None -> If (a, b, Bool false)
    | BinOp (Or, a, b) when size b = None -> If (a, Bool true, b)
    | e -> e in
  List.map (function
    | Fun (f, ps, t, b) -> Fun (f, ps, t, go b)
    | d -> d) program
