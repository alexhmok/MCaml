(* `assert e`: the files a failed assertion runs (see assertion.ml). *)

(* A value of any type, for the code after `assert false`; it never runs. *)
val absurd : string

type kind = Assert | String of String_rt.failure

(* The number N of a new failure file, reporting this position. *)
val register : kind -> Srcloc.t -> int
(* The command that leaves the current function through it. *)
val command : int -> string
(* Both, for an [Assert]. *)
val fail_command : Srcloc.t -> string

(* Is this file one of [files]'s `__assert<N>`? Calling it does nothing to
   the slots of the caller, which does not go on. *)
val is_file : string -> bool

(* Every assertion runtime file, for main.ml to add when a generated file
   runs one. [heap]: the commands that empty the heap after a run. [held]:
   printed text may be waiting for its newline; it is shown first. [used]:
   which files are run. *)
val files :
  heap:string list -> held:bool -> used:(string -> bool)
  -> (string * string list) list

val reset : unit -> unit
