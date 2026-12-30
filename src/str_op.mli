(* String operations in kexpr and the CFG, and the program's string
   literals (see str_op.ml). *)

type arg = V of string | K of int
type hole = Str | Int | Chr | Bool
type piece = Text of string | Hole of hole * arg

type t =
  | Length of arg
  | Equal of arg * arg
  | Differ of arg * arg
  | Compare of arg * arg
  | Get of int * arg * arg
  | Sub of int * arg * arg * arg
  | Make of int * arg * arg
  | Chr of int * arg
  | To_int of arg
  | Parsed
  | Join of piece list
  | Print of piece list
  | Flush

val map_args : (arg -> arg) -> t -> t
val map_vregs : (string -> string) -> t -> t
val vregs : t -> string list
val is_pure : t -> bool
val allocates : t -> bool
val leaves_open : piece list -> bool
val to_string : t -> string

(* The cell number of a literal, new or not; the text of one; all texts,
   in order. *)
val literal : string -> int
val text : int -> string option
val literals : unit -> string list
val reset : unit -> unit
(* The first literal is cell [n]; those there are move. *)
val start_at : int -> unit

(* The operation with its constant operands worked in. *)
val fold : t -> [ `Const of int | `Copy of arg | `Op of t ]
