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

(* Positions of name and string tokens, by physical identity of the
   token's string (see srcloc.ml). [rename_use ~src name] is [name] as a
   new string at [src]'s position; [at_name s f] is [with_loc] at [s]'s
   position when it has one. *)
val note_name : string -> t -> unit
val loc_of_name : string -> t option
val rename_use : src:string -> string -> string
val at_name : string -> (unit -> 'a) -> 'a
(* Positions for errors found after lowering, by surviving name (first
   one noted wins). *)
val note_site : string -> t option -> unit
val at_site : string -> (unit -> 'a) -> 'a
(* Drop all positions but those of the names [keep] picks. *)
val forget_names : keep:(string -> bool) -> unit

(* Location recorded for this exact (physically equal) exception value. *)
val loc_of_exn : exn -> t option

(* Run [f] without disturbing the recorded location of the exception
   currently being handled (for speculative re-checks). *)
val keep_last_exn : (unit -> 'a) -> 'a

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

(* Source order (position in the include-expanded text, then column). *)
val compare : t -> t -> int
(* Forget line map, default file and recorded exception locations. *)
val reset : unit -> unit
