(* Type every function of a program, in the order that lets it type (see
   typing_program.ml). Run after build_sigs, before zonking.

   [refs] gives the refs a lifted helper borrows and [is_loop] tells the
   helpers of `for` loops (For_lift). Errors are raised while [each] maps
   over the definitions, one at most for each, so a driver can collect
   them. *)
val run :
  each:((Ast.def -> unit) -> Ast.def list -> unit) ->
  refs:(string -> (string * Ast.typ) list) ->
  is_loop:(string -> bool) -> Ast.program -> unit
