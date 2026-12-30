(* The string, char and printing functions the compiler supplies
   (see builtins.ml). *)

type hole = Str_op.hole = Str | Int | Chr | Bool
type piece = Text of string | Hole of hole | Flush

val failing : (string * String_rt.failure) list
(* `<name>@<N>` without the `@<N>`, and N. *)
val base : string -> string
val site : string -> int
(* Arguments taken by a function given by its full name. *)
val arity : string -> int option
val shown : string -> string
val is_dotted : string -> bool
(* `print_int` -> `Stdlib.print_int`; not whether the program redefines it. *)
val full : string -> string option

val print_format : string
val string_format : string
val is_format : string -> bool
val parse_format : string -> piece list
val holes : piece list -> hole list
val hole_typ : hole -> Ast.typ
val hole_letter : hole -> char
