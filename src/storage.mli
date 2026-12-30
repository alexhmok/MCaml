(* Where each ref and array literal lives: a fixed place, or a new heap cell
   each time (see storage.ml). *)

(* Decide for every binding of the typed program (after zonking and
   Erase), and take fixed refs out of the parameters of lifted helpers. *)
val run : Ast.program -> Ast.program

(* Is this ref or array (by alpha name, or a top-level array) on the heap? *)
val on_heap : string -> bool

(* The cell of a top-level array that is on the heap. *)
val permanent : string -> int option
val globals_on_heap : string list ref

(* Can a closure that uses this ref or array literal outlive the run of the
   function that made it? *)
val outlived : Ast.program -> string -> bool

(* Say on stderr why each one on the heap is there. *)
val print_report : Ast.program -> unit
val reset : unit -> unit
