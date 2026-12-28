(* Verified replacements of generated files (MCAML_REWRITES=<dir>). *)
val from_env : unit -> (string * string list) list
val apply :
  (string * string list) list ->
  (string * string list) list -> (string * string list) list
