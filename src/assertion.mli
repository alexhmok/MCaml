(* `assert e`: the files a failed assertion runs (see assertion.ml). *)

(* A value of any type, for the code after `assert false`; it never runs. *)
val absurd : string

(* The command that leaves the current function through a new failure
   file reporting this position. *)
val fail_command : Srcloc.t -> string

(* Is this file one of [files]'s `__assert<N>`? Calling it does nothing to
   the slots of the caller, which does not go on. *)
val is_file : string -> bool

(* Every assertion runtime file, for main.ml to add when a generated file
   runs one. [heap]: the commands that empty the heap after a run. *)
val files : heap:string list -> (string * string list) list

val reset : unit -> unit
