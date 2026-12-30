(* After typing: drop type annotations and rewrite the builtins that are
   only shorthand (see erase.ml). *)
val expr : Ast.expr -> Ast.expr
val def : Ast.def -> Ast.def
