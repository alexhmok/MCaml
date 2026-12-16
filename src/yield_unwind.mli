(* MCAML_YIELD_UNWIND=1 (prototype): pause at any call depth by
   unwinding to the scheduler and resuming from continuation files. *)
val enabled : unit -> bool
val runtime_names : string list
val checkpoints :
  ?static_trips:(string * int) list ->
  guarded:(string * int) list ->
  (string * string list) list -> (string * string list) list
val rewrite :
  public_targets:string list -> ?public_entries:string list ->
  (string * string list) list -> (string * string list) list
val private_suffix : string -> (string * string) option
