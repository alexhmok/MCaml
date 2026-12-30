(* Dispatch cost of a closure call (Closure_layout.max_overhead). *)
val apply_overhead : int ref
(* Chain cost of a string operation, its helpers included (string_gen.ml). *)
val string_cost : (Str_op.t -> int) ref
val estimate_block : Cfg.block -> int
val estimate_func : Cfg.cfg_func -> int

(* The target world's command-chain limit (--chain-limit /
   MCAML_CHAIN_LIMIT, default 65536). *)
val chain_limit : int ref
(* A budget given for the default limit, scaled to [chain_limit]. *)
val share_of_chain_limit : int -> int

(* Command-text scanning (yield_unwind's parsing uses it too). *)
val find_from : string -> string -> int -> int option
val contains : string -> string -> bool
val fn_prefix : string
val is_name_char : char -> bool
(* Every `function mcaml:NAME` in a command, with "is it scheduled". *)
val refs : string -> (string * bool) list

(* Vanilla's chain cost of one line, every guard assumed to pass, the
   lines of the functions it calls excluded. *)
val cmd_cost : string -> int
(* The cost of a file from its lines' costs: their sum, except that only
   one branch of the closure dispatcher runs. *)
val sum_lines : (string -> int) -> string list -> int
(* [cost_table files ~stop]: the same summed over lines, callees'
   lines included except those of files in [stop]. *)
val cost_table :
  ?mult:(string -> int) -> (string, string list) Hashtbl.t ->
  stop:(string -> bool) -> string list -> int
