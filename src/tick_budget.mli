(* The per-tick command budget and its settings: see tick_budget.ml. *)
val disabled : unit -> bool
val entry_file_name : (string * 'a) list -> string -> string
val tick_commands : unit -> int
val iter_limit_override : unit -> int option
val checkpoint_overhead : int
