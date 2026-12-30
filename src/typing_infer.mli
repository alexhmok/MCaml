(* State of the second attempt; see typing_infer.ml. *)
type scopes := (string * Typing_unify.scheme) list list
val typed : (string, unit) Hashtbl.t
val deferred : (string * scopes) list ref
val within :
  scopes:scopes -> groups:(int * string list ref) list -> (unit -> 'a) -> 'a
val free_outside :
  (string * Typing_unify.scheme) list -> Ast.typ option ref list

val infer : (string * Ast.typ) list -> Ast.expr -> Ast.typ
val type_fun_def :
  ?extra_env:(string * Ast.typ) list ->
  string -> (string * Ast.typ) list -> Ast.typ -> Ast.expr -> unit
val infer_speculative : (string * Ast.typ) list -> Ast.expr -> Ast.typ
