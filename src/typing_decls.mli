val check_field_type : string -> string -> Ast.typ -> unit
val register_type_decl :
  ?declared:bool -> string -> string list -> Ast.constructor list -> unit
val register_record_decl :
  ?declared:bool -> string -> string list -> (string * Ast.typ) list -> unit
(* Every type declaration of a program, `type .. and ..` groups included. *)
val register_types : Ast.program -> unit
val build_sigs : Ast.program -> unit
val register_ground_sigs : Ast.program -> unit
