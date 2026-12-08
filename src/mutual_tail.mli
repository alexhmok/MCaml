(** Tail calls to other functions (PRODUCTION_PLAN 3a): rewrite a call in
    tail position to a known non-template function into a [TTail] so it
    lowers to [return run function mcaml:<callee>] with no save/restore
    frame. [~epilogue:true] marks a function whose entry file gets code
    appended at its end (dyn-heap public entry), which must keep its
    natural exit. No-op under [MCAML_NO_MUTUAL_TAIL=1]. *)
val run :
  fn_table:(string, Cfg.cfg_func) Hashtbl.t -> ?epilogue:bool -> Cfg.cfg_func -> unit
