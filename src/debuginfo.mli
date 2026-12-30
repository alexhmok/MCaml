(* MCAML_DEBUG_INFO=1 variable map: physical slot -> source variable per
   marker line, written to <out>/debuginfo.json. See debuginfo.ml. *)

(* Called by Regalloc_cfg.alloc (debug builds only) with the pre-rewrite
   CFG, its liveness, a reachability test on block labels and the
   vreg -> slot assignment. Read-only. *)
val record :
  Cfg.cfg_func -> Liveness.instr_liveness ->
  reachable:(int -> bool) -> (string -> string option) -> unit

(* Rename a function's recorded slots (Call_windows' post-regalloc
   renumbering). *)
val rebase : string -> (string -> string) -> unit

(* [keep]: only these functions (dead-function elimination).
   [text_type]: "string" or "char" for a variable of that type, by its
   unique name; ["ref " ^ name] asks for what a ref holds. *)
val write :
  ?keep:(string -> bool) -> text_type:(string -> string option) ->
  string -> unit

(* Debug builds: drop markers that mark no command (superseded, trailing,
   or restating the line already in force). Commands are untouched. *)
val tidy_markers : string list -> string list
