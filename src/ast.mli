type coord_part = Abs of float | Rel of float option | Local of float option
type typ =
    TInt
  | TFloat
  | TBool
  | TUnit
  | TSelector
  | TPos
  | TChar
  | TString
  | TArrStatic of typ * int
  | TArray of typ
  | TMat of typ * int * int
  | TRef of typ
  | TList of typ
  | TAdt of string * typ list
  | TTuple of typ list
  | TVar of typ option ref
  | TParam of string
  | TFun of typ list * typ
type constructor = string * typ list
type pattern =
    PWild
  | PVar of string
  | PInt of int
  | PChar of int
  | PStr of string
  | PCtor of string * pattern list
  | PNil
  | PCons of pattern * pattern
  | PTuple of pattern list
  | PRecord of (string * pattern) list
  | POr of pattern list
  | PAs of pattern * string
  | PAnnot of pattern * typ   (* (p : t); `()` is (_ : unit) *)
type binop =
    Add
  | Sub
  | Mult
  | Div
  | Mod
  | FAdd
  | FSub
  | FMult
  | FDiv
  | Eq
  | Neq
  | Lt
  | Leq
  | Gt
  | Geq
  | And
  | Or
type bitop = Land | Lor | Lxor | Lsl | Lsr | Asr
type expr =
    Int of int
  | Float of float
  | Bool of bool
  | Char of int
  | Str of string
  | Var of string
  | Selector of string
  | Coord of coord_part * coord_part * coord_part
  | Command of string
  | BinOp of binop * expr * expr
  | Let of string * expr * expr
  | If of expr * expr * expr
  | App of string * expr list
  | Seq of expr * expr
  | Array of expr list
  | Index1 of expr * expr
  | IndexSet1 of expr * expr * expr
  | FieldSet of expr * string * expr
  | Unit
  | Ref of expr
  | Deref of expr
  | RefSet of expr * expr
  | For of string * expr * expr * expr
  | Nil
  | Cons of expr * expr
  | Region of typ ref * expr
  | Match of expr * (pattern * expr) list
  | Tuple of expr list
  | Record of (string * expr) list
  | Field of expr * string
  | Lambda of (string * typ) list * expr
  | Closure of string * expr list
  | When of expr * expr   (* only as the direct body of a match arm *)
  | Apply of expr * expr list   (* f x y; gone after partial_app *)
  | LetFun of bool * local_fun list * expr
  | LetAnd of let_binding list * expr   (* let .. and .. in e; gone after alpha *)
  | Annot of expr * typ   (* (e : t); gone after typing (erase.ml) *)
  | Sugar of sugar        (* gone after desugar.ml *)
  (* Source location of the wrapped expression (diagnostics only). The
     parser wraps compound expressions and cmd! commands (statement-
     like; nothing shape-matches a Command child) — never value atoms
     (literals, Var, Selector, Coord, Unit, Nil), so shape matches on
     those are unaffected. Every pass passes Loc through transparently;
     shape matches that look at a COMPOUND child must see through it
     (Ast.strip_loc). It carries no semantics: removing every Loc
     yields the same program, and the canary gate checks the output
     is byte-identical. *)
  | Loc of Srcloc.t * expr
and local_fun = string * (string * typ) list * typ * expr
and let_binding =
    BPat of pattern * expr
  | BFun of local_fun
and sugar =
    IfThen of expr * expr
  | While of expr * expr
  | Downto of string * expr * expr * expr
  | Update of expr * (string * expr) list
  | Function of (pattern * expr) list
  | Append of expr * expr
  | Concat of expr * expr
  | Bit of bitop * expr * expr
  | Pipe of expr * expr   (* x |> f a, i.e. f a x *)
  | Lnot of expr
  | Operator of string
  | AppRight of expr * expr   (* f @@ x *)
  | Assert of Srcloc.t * expr
type def =
    Val of string * expr
  | Fun of string * (string * typ) list * typ * expr
  | TypeDecl of string * string list * constructor list
  | RecordDecl of string * string list * (string * typ) list
  | TypeAlias of string * string list * typ
  | Do of pattern * expr   (* let () = e, let _ = e; gone after desugar *)
  | TypeRec of def list
type program = def list

(* 4a: `pub let` names with the location of their `pub` (reverse parse
   order), set by the parser; main.ml keeps only top-level-file ones. *)
val pub_funs : (string * Srcloc.t) list ref

(* Top-level `let f x = ..` names written without `rec`; compare with ==. *)
val nonrec_funs : string list ref
val mutable_fields : (string * string) list ref
val matrix_rows : expr list -> expr list list option

(* How the parser writes `let f = fun ..` and the pattern `[p; q]`; see
   ast.ml. Gone after desugar.ml. *)
val value_param : string
val list_ctor : string

(* Peel location wrappers off an expression (shallow: only the head). *)
val strip_loc : expr -> expr

(* Run [f], attributing an error it raises to [e]'s own position (its
   [Loc], or a variable's name) when it has one. *)
val at_expr : expr -> (unit -> 'a) -> 'a

(* The expression whose value [e] returns: past lets and sequences. *)
val tail_expr : expr -> expr

(* Direct subexpressions, in source order. *)
val sub_exprs : expr -> expr list

(* Every subexpression satisfying [p] with its location, preorder. *)
val find_locs : (expr -> bool) -> expr -> (expr * Srcloc.t option) list

(* Names a pattern binds, in order; an or-pattern counts once. *)
val pattern_binders : pattern -> string list

(* The or-free patterns a pattern stands for, in matching order. *)
val expand_or : pattern -> pattern list

(* Remove every location wrapper, recursively. *)
val strip_locs : expr -> expr
val strip_locs_def : def -> def

(* The same, and forget the position `assert` prints: two definitions that
   differ only in layout become equal. *)
val strip_positions_def : def -> def

(* [e] with a function applied to its direct subexpressions, and [pat] to
   its patterns. *)
val map_sub : ?pat:(pattern -> pattern) -> (expr -> expr) -> expr -> expr

