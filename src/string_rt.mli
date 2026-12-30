(* The string runtime: commands and helper files (docs/STRINGS_DESIGN.md).
   A string is a cell index of `mcaml:objpool`; a char is its code. *)

type operand = Slot of string | Const of int

type hole =
  | Str of operand          (* a string *)
  | Int of operand          (* written in decimal *)
  | Chr of operand
  | Bool of operand

type piece = Text of string | Hole of hole

(* Constant text as a quoted SNBT string for a value, a filter, a component
   or a macro line. No pass of the compiler takes it for a command. *)
val quote : string -> string
val utf16_length : string -> int

(* [reset] starts a program; [files] are the helpers its commands so far
   need; [quietly f] is [f ()] without counting its own. [budget]: the score helper loops take their price off. *)
val reset : unit -> unit
val quietly : (unit -> 'a) -> 'a
val files : budget:string option -> (string * string list) list
(* Chain cost of commands made here, helpers included, every guard assumed
   to pass and each loop run once: the loops charge what they take to
   [budget] themselves. *)
val price : string list -> int

(* The first argument is the result's slot. [fail] is the command to run,
   guarded, when a position or number is out of range; it must not return
   to the lines after it (`return run function …`). *)
val length : string -> operand -> string list
val equal : string -> operand -> operand -> string list
val not_equal : string -> operand -> operand -> string list
(* With a copy of the string's cell in `mcaml:tmp cell` (cell_share.ml). *)
val equal_text : string -> string -> string list
val compare : string -> operand -> operand -> string list
val nth : fail:string -> string -> operand -> operand -> string list
(* string, start, length *)
val sub : fail:string -> string -> operand -> operand -> operand -> string list
val of_char : string -> operand -> string list
(* length (at most [max_make]), char *)
val make : fail:string -> string -> operand -> operand -> string list
val max_make : int
val char_of_int : fail:string -> string -> operand -> string list
val of_int : string -> operand -> string list
(* Sets `$ok` to whether the string is a number. *)
val to_int : string -> operand -> string list

(* `^`, String.concat of known parts, sprintf. *)
val join : string -> piece list -> string list

(* Chat output is by line: text after the last constant newline is held
   back. [may_be_open]: earlier text may be held. *)
val print : may_be_open:bool -> piece list -> string list
val flush : string list

(* Runs at load, before anything that uses a string. To be made after all
   joins. *)
val init_file : string
val init : unit -> string list
(* The cells of the literals, in order. *)
val literal_cells : unit -> string list
(* Empties the heap but for the cells that stay (main.ml). *)
val reset_file : string
(* Leave a region with the string in this slot; [truncate] empties the
   region, whose first cell has the number in the slot [mark]. *)
val leave_region : truncate:string list -> string -> string -> string list

type failure = Nth | Sub | Make | Chr_range
(* The file [fail] runs: says what was wrong at [where] ("file:line"),
   then does [stop]. [held]: held-back text is shown first. *)
val failure_body :
  held:bool -> where:string -> stop:string list -> failure -> string list
