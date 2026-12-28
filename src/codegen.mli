val compile_def_to_cfg : Ast.def -> Cfg.cfg_func option
val compile_cfg_to_files :
  ?fn_table:(string, Cfg.cfg_func) Hashtbl.t ->
  ?closure_layout:Closure_layout.t ->
  ?epilogue:bool -> ?optimized:bool ->
  Cfg.cfg_func -> (string * string list) list
val prepare_cfg :
  ?fn_table:(string, Cfg.cfg_func) Hashtbl.t -> ?epilogue:bool ->
  ?optimized:bool ->
  Cfg.cfg_func -> unit
val emit_cfg :
  ?fn_table:(string, Cfg.cfg_func) Hashtbl.t ->
  ?closure_layout:Closure_layout.t ->
  ?clobbers:(string option -> string -> bool) ->
  Cfg.cfg_func -> (string * string list) list
val reaches_back :
  (string, Cfg.cfg_func) Hashtbl.t -> string -> string -> bool
