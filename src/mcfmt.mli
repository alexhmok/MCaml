(* MCaml source formatter (mcamlfmt) — see mcfmt.ml for the style and
   the comment re-attachment rules. *)

exception Format_error of string

(* Format a whole source file. Raises Failure "LINE:COL: …" on
   unparsable input and Format_error on input the
   formatter cannot reproduce (e.g. an include directive inside a
   definition). *)
val format_string : ?width:int -> string -> string

(* Print an AST with no source attached (canonical surface syntax). *)
val program_to_string : ?width:int -> Ast.program -> string

(* Comment texts of a source file, in source order. *)
val comments_of : string -> string list

(* Check the formatter's guarantees on a source file: the output parses
   to the same AST (modulo locations), keeps every comment and include
   directive, and is a fixed point. Returns the violations (empty = ok). *)
val verify : ?width:int -> string -> string list
