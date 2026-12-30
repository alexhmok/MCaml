val resolve : Ast.typ -> Ast.typ

(* Unbound variables of a type, added to the given list. *)
val free_tvars : Ast.typ option ref list -> Ast.typ -> Ast.typ option ref list
val fresh_tvar : unit -> Ast.typ
(* A fresh variable that messages call ['name]. *)
val named_tvar : string -> Ast.typ
val string_of_typ : Ast.typ -> string
exception Unify_fail of Ast.typ * Ast.typ
val tvar_bindable : Ast.typ -> string option
val unify : Ast.typ -> Ast.typ -> unit
val unify_msg : Ast.typ -> Ast.typ -> string -> unit
val unify_annot : Ast.typ -> Ast.typ -> string -> unit
val unreached : Ast.typ option ref list ref
val unify_pair : Ast.typ -> Ast.typ -> string -> string * string -> unit
val zonk_default : Ast.typ -> Ast.typ
type scheme = { qvars : Ast.typ option ref list; sbody : Ast.typ; }
val mono : Ast.typ -> scheme
val instantiate : scheme -> Ast.typ
val subst_typarams : (string * Ast.typ) list -> Ast.typ -> Ast.typ
val fresh_instance : string -> Ast.typ
val record_fields_at : string -> Ast.typ list -> (string * Ast.typ) list
val is_value : Ast.expr -> bool
val generalize : (string * scheme) list -> string -> Ast.typ -> scheme
val scheme_free_tvars :
  Ast.typ option ref list -> scheme -> Ast.typ option ref list
val quantify :
  outside:Ast.typ option ref list -> Ast.typ list -> Ast.typ option ref list
val fun_schemes :
  (string, Ast.typ option ref list * Ast.typ list * Ast.typ) Hashtbl.t
val generalize_fun : string -> Ast.typ list -> Ast.typ -> unit
val instantiate_fun :
  Ast.typ option ref list * Ast.typ list * Ast.typ -> Ast.typ list * Ast.typ
(* Set a type variable, recorded on the undo trail. *)
val set_tvar : Ast.typ option ref -> Ast.typ option -> unit
val trailing : bool ref
val trail : (Ast.typ option ref * Ast.typ option) list ref
val undo_to : (Ast.typ option ref * Ast.typ option) list -> unit
val zonk_keep : Ast.typ -> Ast.typ
val reset_state : unit -> unit
