(* MCAML_NESTED_FILES=1 datapack layout: maps flat file names to
   per-function folders as a final driver pass. See layout.ml. *)

val enabled : unit -> bool

(* Reset state and record the user (source-level) top-level function
   names; fails on the reserved name [rt]. *)
val set_user_functions : string list -> unit

(* The files one function's codegen produced (pre-tick_split). *)
val register_function_files : string -> (string * string list) list -> unit

(* Driver-synthesized runtime files: [rt/<name>] / root respectively. *)
val register_shared : (string * string list) list -> unit
val register_root : (string * string list) list -> unit

(* Nest names and rewrite [function mcaml:] references; identity when
   the flag is off. *)
val finalize : (string * string list) list -> (string * string list) list
