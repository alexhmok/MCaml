(* Entry points + dead-function elimination (PRODUCTION_PLAN 4a).
   See dfe.ml. *)

(* Names in every [function mcaml:NAME] token of a command. *)
val refs_of_cmd : string -> string list

(* Functions reachable from the entries over the post-Phase-2 table. *)
val reachable_functions :
  (string, Cfg.cfg_func) Hashtbl.t -> string list -> (string, unit) Hashtbl.t

(* The table restricted to the given live set. *)
val restrict :
  (string, Cfg.cfg_func) Hashtbl.t -> (string, unit) Hashtbl.t ->
  (string, Cfg.cfg_func) Hashtbl.t

(* Keep the files reachable from [roots] via [function mcaml:] tokens. *)
val sweep_files :
  roots:string list -> (string * string list) list ->
  (string * string list) list

(* Names written literally in cmd! strings (exempt from the dangling check). *)
val user_cmd_refs : (string, Cfg.cfg_func) Hashtbl.t -> (string, unit) Hashtbl.t

(* Fails if a kept file is owned by a function walk 1 found dead, or
   references a missing file (other than a cmd! literal). *)
val check_consistent :
  owner:(string -> string option) -> user_refs:(string, unit) Hashtbl.t ->
  (string, unit) Hashtbl.t -> (string * string list) list -> unit
