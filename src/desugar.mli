(* Surface forms -> core language, between parsing and alpha. See
   desugar.ml. *)

(* [each] (default List.map) maps the rewriting over the definitions, so
   a driver can collect one error per definition. Raises Typing.Error. *)
val run :
  ?each:((Ast.def -> Ast.def) -> Ast.def list -> Ast.def list) ->
  Ast.program -> Ast.program

(* The operator a compiler-supplied function stands for ("__append" is
   "@"), for error messages. *)
val source_name : string -> string option

(* The function holding the top-level `let () = e` and `let _ = e`. *)
val main_name : string

(* Does the expression plainly end in a unit form? *)
val ends_in_unit : Ast.expr -> bool

(* What [a op b] evaluates to on int32 values. *)
val fold_bit : Ast.bitop -> int -> int -> int

(* Every operator that can be written as a function, `( + )`. *)
type operator
val operators : (string * operator) list
