(* Commands for the string operations of the CFG. *)

(* Can printed text be waiting for its newline anywhere in the program? To
   be set before any code is generated. *)
val held : bool ref

(* [commands dest op]; the helper files they need: String_rt.files. *)
val commands : string option -> Str_op.t -> string list
