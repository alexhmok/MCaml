val disabled : unit -> bool
val reset_cmd : target_fname:string -> string
val entry_file_name : (string * 'a) list -> string -> string
val tick_commands : unit -> int
val legacy_iter_limit_override : unit -> int option
val guard_overhead : int
val run :
  guarded:(string * int) list ->
  (string * string list) list -> (string * string list) list
