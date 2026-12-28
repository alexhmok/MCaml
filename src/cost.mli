val k_max_captured : int ref
val estimate_block : Cfg.block -> int
val estimate_func : Cfg.cfg_func -> int

(* The target world's command-chain limit (--chain-limit /
   MCAML_CHAIN_LIMIT, default 65536). *)
val chain_limit : int ref
(* A budget given for the default limit, scaled to [chain_limit]. *)
val share_of_chain_limit : int -> int
