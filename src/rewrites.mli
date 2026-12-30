(* Verified replacements of generated files (MCAML_REWRITES=<dir>). *)
val from_env : unit -> (string * string list) list
(* The program with the rewrites in place, and the files (with their
   length) that need a checkpoint because of a loop the rewrites added.
   [guarded]: the functions that already have one. *)
val apply :
  guarded:string list ->
  (string * string list) list ->
  (string * string list) list ->
  (string * string list) list * (string * int) list
