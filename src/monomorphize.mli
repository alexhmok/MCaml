val run : (string, Cfg.cfg_func) Hashtbl.t -> unit
val is_pseudo_arr : Cfg.vreg -> bool
val aid_of_pseudo : Cfg.vreg -> string
val is_sentinel_aid : Cfg.aid -> bool
val sentinel_index : Cfg.aid -> int
