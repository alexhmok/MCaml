(* `&&` and `||` as `if` where running the right side may stop the program
   or print (see short_circuit.ml). *)
val run : Ast.program -> Ast.program
