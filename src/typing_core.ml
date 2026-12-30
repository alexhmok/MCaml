(* typing_core.ml — shared base of the typing units (split from
   typing.ml in refactor step 7): the [Error] exception every unit
   raises (main.ml catches it as [Typing.Error] through the facade),
   plus the global mutable environments (function signatures, global
   vals, ADT/record declarations). *)
open Ast

exception Error of string

(* Global function signature table. Populated by [build_sigs] on the
   post-for_lift program. Consulted by the [App] rule so that calls type
   against the callee's declared parameter/return types instead of the
   legacy "always TInt" fallback. Lookup miss => TInt fallback
   (preserves behavior for synthesized helpers and any untyped callees). *)
let fun_sigs : (string, typ list * typ) Hashtbl.t = Hashtbl.create 16

(* Phase G: type environment for top-level `val` definitions. Populated
   by [register_global_val] from main.ml before Phase 1 runs. The Var
   typing arm falls back to this table when a name is not in the local
   env, so per-function typing sees global vals as if they were
   free-variable bindings of the declared type. *)
let global_vals : (string, typ) Hashtbl.t = Hashtbl.create 4

let register_global_val (name : string) (ty : typ) : unit =
  Hashtbl.replace global_vals name ty

(* ---- Phase D: nominal ADT environment ------------------------------- *)

(* type name -> (param names in decl order, constructor list). G4:
   the value widened to carry the decl's own type-param list ([] for
   non-parameterized decls) so ctor use/pattern sites can build the
   TParam -> actual-arg substitution (§13.11 decision 2/6). *)
let adt_decls : (string, string list * constructor list) Hashtbl.t =
  Hashtbl.create 8

(* ctor name -> (owning type, field types, tag).
   Tags are declaration-order indices 0..n-1; D5's decision trees
   dispatch on them with `execute if score ... matches <tag>` and D4's
   cell layout stores them in the `tag` field. Constructors share ONE
   global namespace (like OCaml within a module) so an unqualified
   ctor in a pattern resolves without a type ascription. *)
let ctor_info : (string, string * typ list * int) Hashtbl.t = Hashtbl.create 16

let is_constructor (name : string) : bool = Hashtbl.mem ctor_info name

(* ---- D8: nominal record environment --------------------------------- *)

(* record type name -> (type parameters, fields in declaration order).
   Disjoint from adt_decls by construction (registration rejects collisions), but a
   record VALUE still types as TAdt name — no new typ constructor —
   so param passing, field representability, and the D5 region-return
   rejection reuse the TAdt arms. *)
let record_decls : (string, string list * (string * typ) list) Hashtbl.t =
  Hashtbl.create 8

(* field name -> (owner record type, decl-order index, field type).
   ONE GLOBAL FIELD NAMESPACE (mirrors D3's global ctor namespace):
   a field name belongs to at most one record type, which is what lets
   `{ x = 1; y = 2 }` and `r.x` resolve without type annotations. *)
let record_fields : (string, string * int * typ) Hashtbl.t =
  Hashtbl.create 16

(* The parameters of a declared type, [None] for an unknown name. *)
let type_params (name : string) : string list option =
  match Hashtbl.find_opt adt_decls name, Hashtbl.find_opt record_decls name with
  | Some (ps, _), _ | None, Some (ps, _) -> Some ps
  | None, None -> None


(* Set by [build_sigs]: from then on every top-level function is in
   [fun_sigs], so typing a call to a name that is neither a local,
   a constructor nor a registered function is an unbound-function
   error rather than the pre-build_sigs TInt fallback (which for_lift's
   oracle still relies on). *)
let sigs_complete : bool ref = ref false

(* Helpers for_lift cut out of a def (lambdas, loops, local functions
   with captures): helper -> enclosing def. A helper's signature shares
   tvars with its parent's params (its captures), and only the parent
   uses it, so those tvars must not block the parent's generalization
   (see Typing_unify.global_free_tvars). *)
let lambda_parent : (string, string) Hashtbl.t = Hashtbl.create 16

(* A function for_lift cut out of a def. *)
type lifted_fun = {
  params : (string * typ) list;       (* captures first *)
  n_caps : int;
  ret : typ;
  body : expr;
  borrowed : (string * typ) list;     (* refs used by name *)
  group : int;                        (* same for one `let rec .. and ..` *)
}

(* Local functions not typed yet. [infer] types one at its first call, so
   the rest of the enclosing def sees its real types instead of variables
   solved too late. *)
let pending_local : (string, lifted_fun) Hashtbl.t = Hashtbl.create 16

let lambda_defs : (string, lifted_fun) Hashtbl.t = Hashtbl.create 16

(* The body of each lifted `for` loop, with its variable and the refs it
   borrows. [infer] types it at the call that starts the loop, in the
   scope the loop was written in. *)
let loop_bodies : (string, string * expr * (string * typ) list) Hashtbl.t =
  Hashtbl.create 16

(* Typing_program's second attempt: definitions are typed after the ones
   they use, and local functions and let-bound lambdas are generalized. *)
let general : bool ref = ref false

(* What to call a compiler-named function in a message. *)
let shown_as : (string, string) Hashtbl.t = Hashtbl.create 16

let shown (f : string) : string =
  Option.value (Hashtbl.find_opt shown_as f) ~default:f

(* Types under which lifted functions borrow an enclosing def's ref, by
   ref name: tied to the ref's real type where it is bound. *)
let borrowed_refs : (string, typ) Hashtbl.t = Hashtbl.create 16

(* Language-server support (lsp/): observe every let/pattern binder the
   typing walk meets, with its (not yet zonked) type. A no-op unless a
   client installs a hook, so compilation is unaffected. *)
let on_bind : (string -> typ -> unit) ref = ref (fun _ _ -> ())

(* The function being typed, and the functions with a comparison whose
   operands had no known type there and so became int. *)
let current_fun = ref ""
let compares_unknown : (string, unit) Hashtbl.t = Hashtbl.create 16

(* The same binders' types, by (unique) name: region_check.ml. *)
let bind_types : (string, typ) Hashtbl.t = Hashtbl.create 64
let bound x t =
  Hashtbl.replace bind_types x t;
  !on_bind x t

(* Clear every table above, so one process can type several programs
   in turn (the language server re-analyzes on each edit). *)
let reset_tables () : unit =
  Hashtbl.reset fun_sigs;
  Hashtbl.reset global_vals;
  Hashtbl.reset adt_decls;
  Hashtbl.reset ctor_info;
  Hashtbl.reset record_decls;
  Hashtbl.reset record_fields;
  Hashtbl.reset lambda_parent;
  Hashtbl.reset pending_local;
  Hashtbl.reset lambda_defs;
  Hashtbl.reset loop_bodies;
  general := false;
  Hashtbl.reset shown_as;
  Hashtbl.reset borrowed_refs;
  Hashtbl.reset bind_types;
  Hashtbl.reset compares_unknown;
  sigs_complete := false
