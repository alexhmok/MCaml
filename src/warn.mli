(* Compiler warnings: names, defaults and `-w` syntax in warn.ml. *)

type kind =
  | Unused_variable | Unused_definition | Lost_executor
  | Unused_parameter | Shadowing

type t = { kind : kind; loc : Srcloc.t option; msg : string }

type config = { on : kind list; fatal : bool }
val default_config : config

(* [configure opt c spec]: apply one -w SPEC; [opt] names its origin in
   the error for an unknown warning (Failure). *)
val configure : string -> config -> string -> config

(* On the PARSED program (before alpha-renaming). *)
val check_names : Ast.program -> t list
val check_definitions : entries:string list -> Ast.program -> t list

(* On the parsed program and the scheduler's final files. *)
val check_executor :
  owner:(string -> string option) -> Ast.program ->
  (string * string list) list -> t list

(* What a command takes from whoever runs it ("@s", "~", …), if anything. *)
val needs_context : string -> string option

(* The enabled ones located in [top_file], in source order. *)
val select : config -> top_file:string -> t list -> t list
val to_string : t -> string

(* Print the selected ones on stderr; with `-w error`, exit 2 if any. *)
val report : config -> top_file:string -> t list -> unit
