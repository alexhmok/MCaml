val obj_name : string
val is_comparison : Ast.binop -> bool
val cmd_score_set : string -> int -> string
val cmd_score_copy : string -> string -> string
val cmd_score_binop : string -> Ast.binop -> string -> string -> string list
val cmd_arr_lit_const : string -> int list -> string
val cmd_arr_lit_dyn : string -> string list -> string list
val cmd_arr_get_static : string -> string -> int -> string
val cmd_arr_get : string -> string -> string -> string list
val macro_helper_body : string -> string
val cmd_arr_set_static : string -> int -> string -> string
val cmd_arr_set : string -> string -> string -> string list
val macro_setter_body : string -> string
val cmd_array_const : string -> int -> int -> string list
val cmd_array_make : string -> string -> string -> string list
val cmd_array_get : string -> string -> string -> string list
val cmd_array_set : string -> string -> string -> string list
val cmd_array_len : string -> string -> string list
val cmd_array_lit : string -> int list -> (int * string) list -> string list
val cmd_obj_field_set : string -> int -> string -> string list
val obj_field_set_body : int -> string
val array_get_body : string
val array_set_body : string
val array_len_body : string
val array_make_files : (string * string list) list
val cmd_cons : string -> string -> string -> string list
val cmd_cons_head : string -> string -> string list
val cmd_cons_tail : string -> string -> string list
val cons_head_body : string
val cons_tail_body : string
val cmd_adt_alloc : string -> int -> string list -> string list
val cmd_obj_tag_get : string -> string -> string list
val cmd_obj_field_get : string -> string -> int -> string list
val obj_tag_body : string
val obj_field_body : int -> string
val cmd_closure_make : string -> int -> string list -> string list
val cmd_apply : string -> string list -> string list
(* The shared copy of one heap cell (cell_share.ml). *)
val obj_cell_body : string
val cmd_cell_copy : string -> string list
val cmd_cell_read : string -> string -> string
(* [apply] and [apply_jump] for these codes; [apply_jump] is a branch per
   code until [lower_apply_jump], the last pass, makes it a macro line. *)
val apply_dispatch_files : int list -> (string * string list) list
val parse_apply_branch : string -> (string * string) option
val lower_apply_jump : string list -> string list
val apply_dispatch_trampoline_body : int -> int -> string -> string list
val cmd_tail_jump : string -> string list -> string list
val cmd_call_helper_body :
  slots:string list -> known:(string * int) list ->
  call_cmds:string list -> string list
val cmd_region_enter : int -> string list
val cmd_region_exit_primitive : int -> string list
val cmd_region_exit_list_int : int -> string -> string list
val region_walker_list_stash_body : string list
val region_walker_list_rebuild_body : string list
val region_truncate_objpool_body : int -> string list

(* The cells that stay on the heap between runs: keep a copy, restore it. *)
val keep_cells : string list -> string
val restore_pool : string list -> string list
