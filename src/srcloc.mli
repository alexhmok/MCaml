(* Source locations for diagnostics — see srcloc.ml for the
   with_loc/loc_of_exn attribution protocol. *)

type t = { file : string; line : int; col : int }

val none : t

(* Index i = line i+1 of the include-expanded text -> (file, line). *)
val set_line_map : (string * int) array -> unit

(* File name reported for positions outside the line map (no map set). *)
val set_default_file : string -> unit

val of_lexpos : Lexing.position -> t
val to_string : t -> string

(* Innermost enclosing source location of the running pass. *)
val current : t option ref

(* Run [f] with [current] set to [l]; restores on normal and exceptional
   exit, recording [l] as the location of an escaping exception unless
   an inner [with_loc] already did. *)
val with_loc : t -> (unit -> 'a) -> 'a

(* Location recorded for this exact (physically equal) exception value. *)
val loc_of_exn : exn -> t option

(* MCAML_DEBUG_INFO=1: emit source-line markers (see srcloc.ml). *)
val debug_info : bool

(* Source-facing names for messages: [user_var "x_3" = "x"] (alpha's
   suffix); [user_fun] maps a compiler-made function to the user
   function it was derived from (by recorded provenance, see
   [register_derived]); [is_lifted] holds for a for-loop body or lambda
   helper (or a clone of one). *)
type derivation = Lifted | Clone
val register_derived : derived:string -> from:string -> derivation -> unit
val user_var : string -> string
val user_fun : string -> string
val is_lifted : string -> bool
