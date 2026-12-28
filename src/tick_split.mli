val run : (string * string list) list -> (string * string list) list

(* The per-file command budget (MCAML_TICK_BUDGET, default 50000
   scaled by Cost.chain_limit).
   codegen_cfg's arm outliner caps arm size by it: tick_split never
   splits an arm file, so an arm must fit in one chunk. *)
val budget : unit -> int

(* Budget counted in lines (historical) rather than vanilla chain cost:
   MCAML_YIELD_UNWIND=0 or MCAML_SPLIT_BY_LINES=1. *)
val by_lines : unit -> bool
