type entry =
  | Cmd of (Cfg.vreg * Cfg.polarity) list * string * bool
  | Mark of string
type state = {
  cfg : Cfg.cfg_func;
  liveness : Liveness.instr_liveness;
  mutable main_cmds : entry list;
  mutable helpers : (string * string list) list;
  mutable helper_ctr : int;
  mutable arm_ctr : int;
  recursive_call : string -> bool;
  clobbers : string option -> string -> bool;
  emitted_macros : (Cfg.aid, unit) Hashtbl.t;
  emitted_setters : (Cfg.aid, unit) Hashtbl.t;
  mutable heap_get_pools : Ast.heap_pool list;
  mutable heap_set_pools : Ast.heap_pool list;
  cell_form : int * int -> Cell_share.form;
  mutable emit_obj_cell : bool;
  mutable emit_cons_head : bool;
  mutable emit_cons_tail : bool;
  mutable emit_obj_tag : bool;
  mutable obj_field_indices : int list;
  mutable region_exit_levels : int list;
  mutable emit_region_walker_list : bool;
  closure_layout : Closure_layout.t;
}
val emit :
  ?closure_layout:Closure_layout.t ->
  ?recursive_call:(string -> bool) ->
  ?clobbers:(string option -> string -> bool) ->
  Cfg.cfg_func -> (string * string list) list
