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

(* Internal error if a kept file is a function walk 1 found dead. *)
val check_consistent :
  functions:string list -> (string, unit) Hashtbl.t ->
  (string * string list) list -> unit

(* Entry names from MCAML_ENTRIES and -e/--entry arguments. *)
val requested_entries : string list -> string list
