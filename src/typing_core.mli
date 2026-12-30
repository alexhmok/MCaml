exception Error of string
val fun_sigs : (string, Ast.typ list * Ast.typ) Hashtbl.t
val global_vals : (string, Ast.typ) Hashtbl.t
val register_global_val : string -> Ast.typ -> unit
val adt_decls : (string, string list * Ast.constructor list) Hashtbl.t
val ctor_info : (string, string * Ast.typ list * int) Hashtbl.t
val is_constructor : string -> bool
val record_decls : (string, (string * Ast.typ) list) Hashtbl.t
val record_fields : (string, string * int * Ast.typ) Hashtbl.t

(* True once build_sigs has registered every top-level function. *)
val sigs_complete : bool ref

(* Lambda helper -> the def for_lift lifted it from. *)
val lambda_parent : (string, string) Hashtbl.t
(* Language server: called with each let/pattern binder and its type. *)
val pending_local :
  (string,
   (string * Ast.typ) list * Ast.typ * Ast.expr * (string * Ast.typ) list)
  Hashtbl.t
val shown_as : (string, string) Hashtbl.t
val shown : string -> string
val borrowed_refs : (string, Ast.typ) Hashtbl.t
val on_bind : (string -> Ast.typ -> unit) ref
val bind_types : (string, Ast.typ) Hashtbl.t
val bound : string -> Ast.typ -> unit

(* Empty every table above (re-analysis in one process). *)
val reset_tables : unit -> unit
