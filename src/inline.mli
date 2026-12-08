val make_rewriter :
  event_id:int -> args:Cfg.vreg array -> Cfg.vreg -> Cfg.vreg
val run : (string, Cfg.cfg_func) Hashtbl.t -> unit
val run_post :
  m3a:(Cfg.cfg_func -> unit) -> keep:(string -> bool) ->
  order:string list -> (string, Cfg.cfg_func) Hashtbl.t -> string list
