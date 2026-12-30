(* tick_budget.ml — the per-tick command budget and its settings, shared
   by the scheduler (yield_unwind.ml) and main.ml.

     MCAML_TICK_COMMANDS=N    commands per tick (default 60000 scaled by
                              the chain limit: --chain-limit /
                              MCAML_CHAIN_LIMIT, default 65536)
     MCAML_LOOP_ITER_LIMIT=N  price every checkpoint at budget / N, i.e.
                              about N loop iterations per tick, ignoring
                              what an iteration costs (tests use it to
                              force pauses)
     MCAML_NO_TICK_GUARD=1    no checkpoints: a run never pauses *)

let default_tick_commands () = max 1 (Cost.share_of_chain_limit 60000)

let tick_commands () : int =
  try
    let s = Sys.getenv "MCAML_TICK_COMMANDS" in
    let n = int_of_string s in
    if n < 1 then 1 else n
  with Not_found | Failure _ -> default_tick_commands ()

let iter_limit_override () : int option =
  try
    let s = Sys.getenv "MCAML_LOOP_ITER_LIMIT" in
    let n = int_of_string s in
    Some (if n < 1 then 1 else n)
  with Not_found | Failure _ -> None

(* The checkpoint's own two commands. *)
let checkpoint_overhead = 2

let disabled () : bool =
  try Sys.getenv "MCAML_NO_TICK_GUARD" = "1" with Not_found -> false

(* The file every iteration of [fname] enters: [<fname>__body] when LICM
   split off a preheader wrapper, else [<fname>]. *)
let entry_file_name (files : (string * 'a) list) (fname : string) : string =
  let body = fname ^ "__body" in
  if List.exists (fun (n, _) -> n = body) files then body else fname
