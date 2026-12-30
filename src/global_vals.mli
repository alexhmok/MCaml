(* Phase G: collect top-level `val` array literals (name, type, encoded
   ints), registering each with Typing and Knormal. Raises Failure on a
   val main.ml cannot compile (non-literal RHS/element, Q16.16 range). *)
val collect : Ast.program -> (string * Ast.typ * int list) list

(* The same after [Storage.run], which decides where string literals start. *)
val after_permanent :
  (string * Ast.typ * int list) list -> (string * Ast.typ * int list) list
