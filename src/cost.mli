val k_max_captured : int ref
val estimate_block : Cfg.block -> int
val estimate_func : Cfg.cfg_func -> int

(* maxCommandChainLength model (see cost.ml). [legacy ()] is true under
   MCAML_COST_MODEL=lines (historical one-per-line pricing). *)
val legacy : unit -> bool
val chain_target : unit -> int
val line_cost : callee:(string -> int) -> string -> int
val file_cost : (string * string list) list -> string -> int