(* The compiler's command-line parser. See cli.ml. *)

type t = {
  out_dir : string option;
  input : string option;
  entries : string list;
  chain_limit : int option;
  warnings : string list;
}

(* Arguments without argv[0]. Raises Failure on a malformed option. *)
val parse : string list -> t

(* Entry names from MCAML_ENTRIES (Failure if set but naming none). *)
val env_entries : unit -> string list

(* Chain limit from MCAML_CHAIN_LIMIT (Failure if not a valid limit). *)
val env_chain_limit : unit -> int option

(* Fails on MCAML_YIELD_UNWIND=0 (the removed tick guard). *)
val reject_removed_settings : unit -> unit
