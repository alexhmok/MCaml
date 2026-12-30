type shape = { code : int; fname : string; n_captured : int; n_args : int; }
type t = {
  shapes : (string, shape) Hashtbl.t;
  by_code : shape array;
}
val empty : t
val compute : (string, Cfg.cfg_func) Hashtbl.t -> t
val code_of : t -> string -> int

(* Chain cost of a dispatch, argument copies aside, at its worst shape. *)
val max_overhead : t -> int
(* Commands a dispatched call of this lambda costs beyond a direct one;
   None if nothing dispatches to it. *)
val extra_per_call : ?live:(string -> bool) -> t -> string -> int option
