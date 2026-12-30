(* `&&` and `||` as `if`, except where nothing can tell whether the right
   side ran (see short_circuit.ml). *)
val run : Ast.program -> Ast.program
