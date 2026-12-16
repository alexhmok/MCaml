val is_synthetic_name : string -> bool
val ref_captures_of : string -> (string * Ast.typ) list
val run : Ast.program -> Ast.program
(* Restart helper numbering (language server re-analysis). *)
val reset : unit -> unit
