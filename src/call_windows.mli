(** Call-graph-aware slot windows (PRODUCTION_PLAN 3b). Run once after
    every function is register-allocated: renames each function's
    [$rK] slots to [$r(K+base)] with [base] above every slot its
    transitive callees use (call-graph SCCs share one base), and returns
    [clobbers]: can a call to [Some callee] (or a closure application,
    [None]) write [slot]? *)
type t = { clobbers : string option -> string -> bool; }

val disabled : unit -> bool

(** Synchronous function invocations in a raw command string:
    [Some name] per `function mcaml:<name>` (also under `execute … run`,
    `return run`, `with storage`), [None] per any other target (other
    namespace, #tag); `schedule function` is not a call. *)
val command_calls : string -> string option list

val run :
  (string, Cfg.cfg_func) Hashtbl.t -> Closure_layout.t -> string list -> t
