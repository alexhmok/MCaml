type coord_part = Abs of float | Rel of float option | Local of float option
type typ =
    TInt
  | TFloat
  | TBool
  | TUnit
  | TSelector
  | TPos
  | TArrStatic of typ * int
  | TArrDyn of typ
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
  | PCtor of string * pattern list
  | PNil
  | PCons of pattern * pattern
  | PTuple of pattern list
  | PRecord of (string * pattern) list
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
type heap_pool = PoolScratch | PoolPermheap
type expr =
    Int of int
  | Float of float
  | Bool of bool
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
  | Index2 of expr * expr * expr
  | IndexSet1 of expr * expr * expr
  | IndexSet2 of expr * expr * expr * expr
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
type def =
    Val of string * expr
  | Fun of string * (string * typ) list * typ * expr
  | TypeDecl of string * string list * constructor list
  | RecordDecl of string * (string * typ) list
type program = def list

(* 4a: `pub fun` names with the location of their `pub` (reverse parse
   order), set by the parser; main.ml keeps only top-level-file ones. *)
val pub_funs : (string * Srcloc.t) list ref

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

(* Remove every location wrapper, recursively (tests compare AST shapes). *)
val strip_locs : expr -> expr
val strip_locs_def : def -> def

