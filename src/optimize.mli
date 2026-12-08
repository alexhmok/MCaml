val m3a_fixedpoint : Cfg.cfg_func -> unit
val run_core : ?fn_table:(string, Cfg.cfg_func) Hashtbl.t -> Cfg.cfg_func -> unit
val run : ?fn_table:(string, Cfg.cfg_func) Hashtbl.t -> Cfg.cfg_func -> unit
val finish : ?fn_table:(string, Cfg.cfg_func) Hashtbl.t -> Cfg.cfg_func -> unit
