(* The tick scheduler (default): pause at any call depth by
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

(* The file a failed assertion ends in, and that file with the one that
   cleans up on the next tick ([heap]: how to empty the heap). [rewrite]
   makes every caller of [fail_file] stop too. *)
val fail_file : string
val abort_files : heap:string list -> (string * string list) list
