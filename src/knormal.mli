type kexpr =
    KUnit
  | KInt of int
  | KVar of string
  | KStr of string
  | KCommand of string
  (* MCAML_DEBUG_INFO only: source position of the code that follows.
     No runtime effect; lowers to Cfg.IMark. Always sits in the first
     slot of a KSeq. *)
  | KMark of Srcloc.t
  | KBinOp of Ast.binop * string * string
  | KLet of string * kexpr * kexpr
  | KIf of string * kexpr * kexpr
  | KSeq of kexpr * kexpr
  | KCall of string * string list
  | KLoop of string * string list
  | KArrLitConst of string * int list
  | KArrLitDyn of string * string list
  | KArrGetStatic of string * string * int
  | KArrGet of string * string * string
  | KArrSetStatic of string * int * string
  | KArrSet of string * string * string
  | KArrayConst of string * int * int
  | KArrayMake of string * string * string
  | KArrayGet of string * string * string
  | KArraySet of string * string * string
  | KArrayLen of string * string
  | KString of string option * Str_op.t
  | KArrayLit of string * int list * (int * string) list
  | KCons of string * string * string
  | KHead of string * string
  | KTail of string * string
  | KRegion of kexpr * Ast.typ * string option
  | KAdtAlloc of string * int * string list
  | KTagGet of string * string
  | KFieldGet of string * string * int
  | KFieldSet of string * int * string
  | KClosureMake of string * string * string list
  | KApply of string option * string * string list
val register_global_array : string -> string -> int -> unit
val seed_ref_env : Ast.program -> unit
val normalize_fun : (string * Ast.typ) list -> Ast.expr -> kexpr

(* Clear all lowering state (language server re-analysis). *)
val reset : unit -> unit
