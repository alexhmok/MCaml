(* The compiler's command-line parser. See cli.ml. *)

type t = {
  out_dir : string option;
  input : string option;
  entries : string list;
}

(* Arguments without argv[0]. Raises Failure on a malformed option. *)
val parse : string list -> t

(* Entry names from MCAML_ENTRIES (Failure if set but naming none). *)
val env_entries : unit -> string list
