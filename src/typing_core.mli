exception Error of string
val fun_sigs : (string, Ast.typ list * Ast.typ) Hashtbl.t
val global_vals : (string, Ast.typ) Hashtbl.t
val register_global_val : string -> Ast.typ -> unit
val adt_decls : (string, string list * Ast.constructor list) Hashtbl.t
val ctor_info : (string, string * Ast.typ list * int) Hashtbl.t
val is_constructor : string -> bool
val record_decls :
  (string, string list * (string * Ast.typ) list) Hashtbl.t
val record_fields : (string, string * int * Ast.typ) Hashtbl.t
val type_params : string -> string list option

(* True once build_sigs has registered every top-level function. *)
val sigs_complete : bool ref

(* Lifted helper -> the def for_lift lifted it from. *)
val lambda_parent : (string, string) Hashtbl.t

(* What for_lift lifted, for typing (see typing_core.ml). *)
type lifted_fun = {
  params : (string * Ast.typ) list;
  n_caps : int;
  ret : Ast.typ;
  body : Ast.expr;
  borrowed : (string * Ast.typ) list;
  group : int;
}
val pending_local : (string, lifted_fun) Hashtbl.t
val lambda_defs : (string, lifted_fun) Hashtbl.t
val loop_bodies :
  (string, string * Ast.expr * (string * Ast.typ) list) Hashtbl.t

(* Set while Typing_program makes its second, more general attempt. *)
val general : bool ref
val shown_as : (string, string) Hashtbl.t
val shown : string -> string
val borrowed_refs : (string, Ast.typ) Hashtbl.t
(* Language server: called with each let/pattern binder and its type. *)
val on_bind : (string -> Ast.typ -> unit) ref
val bind_types : (string, Ast.typ) Hashtbl.t
val current_fun : string ref
val compares_unknown : (string, unit) Hashtbl.t
val bound : string -> Ast.typ -> unit

(* Empty every table above (re-analysis in one process). *)
val reset_tables : unit -> unit
