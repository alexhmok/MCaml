type coord_part = Abs of float | Rel of float option | Local of float option
type typ = TInt | TFloat | TBool | TUnit | TSelector | TPos
         | TChar                      (* a UTF-16 code unit; see string_rt.ml *)
         | TString                    (* immutable; the index of a heap cell *)
         | TArrStatic of typ * int    (* static array: element type, compile-time length *)
         | TArray of typ             (* `t array`: a heap value, one int handle *)
         | TMat of typ * int * int    (* element type, rows, cols *)
         | TRef of typ                (* ref cell holding T *)
         | TList of typ               (* cons list: element type; handle at runtime *)
         | TAdt of string * typ list  (* Phase D: nominal user-declared ADT; runtime value is an objpool handle (or a small-int for nullary-only enums — D4 decides). G4: type args — [] for non-parameterized decls; §13.11 decision 1. *)
         | TTuple of typ list         (* D7: structural tuple; runtime value is an objpool handle to a {tag:0, f0...} cell *)
         | TVar of typ option ref     (* Phase E: unification variable — None = unbound, Some t = destructively linked (§13.10 decision 1). Only typing.ml (and the parser, for omitted annotations) ever mints one; main.ml zonks every def before knormal so no pass below typing sees a TVar. Schemes live in typing.ml's env, NOT here (decision 2). *)
         | TParam of string           (* G4: decl-side type variable — a BINDER, not a unification var. Legal only inside a registered ctor field type until substituted at every use/pattern site; never reaches unify unsubstituted (§13.11 decision 2). *)
         | TFun of typ list * typ     (* Phase F: n-ary uncurried arrow type, NO partial application in v1 (§13.12 decision 1). Runtime value is a closure handle — one objpool cell reference, exactly one scoreboard int like every other handle type. A THIRD sibling to TAdt/TParam, not a replacement for either. *)

(* Phase D: one constructor of a declared ADT: name + field types.
   Constructor names must be Capitalized (validated at registration in
   typing.ml) so patterns can distinguish `Circle` (ctor) from `x` (var). *)
type constructor = string * typ list

(* Phase D: patterns for `match`. PCtor covers both nullary (`Point`)
   and applied (`Circle(r)`, `Node(l, r)`) constructor patterns. *)
type pattern =
  | PWild                              (* _ *)
  | PVar of string                     (* binds the scrutinee (sub)value *)
  | PInt of int                        (* integer literal pattern *)
  | PChar of int
  | PStr of string
  | PCtor of string * pattern list     (* constructor pattern, possibly nested *)
  (* D6: builtin-list patterns. Dedicated variants, NOT PCtor with magic
     names — Nil/Cons must stay out of ctor_info so they can never leak
     into expression typing's ctor fallback and allocate {tag:0} cells
     behind the -1 sentinel ABI (§13.5 D6 note). *)
  | PNil                               (* [] — matches the -1 sentinel *)
  | PCons of pattern * pattern         (* h :: t *)
  (* D7: tuple pattern. Dedicated variant per the D6 precedent — tuples
     are structural and never enter the ctor namespace. Always a
     complete single-ctor signature, so match dispatch reads no tag. *)
  | PTuple of pattern list             (* (p1, p2, ...) — arity >= 2 *)
  (* D8: record pattern. Fields may appear in any order and may be
     omitted (missing = PWild). Owner type resolves from the field
     names (one global field namespace). Like tuples: single-ctor
     complete signature, zero tag reads. *)
  | PRecord of (string * pattern) list (* { x = p; ... } *)
  (* [p1 | p2 | ...] — at least two alternatives, never directly nested
     (the parser flattens). Every alternative binds the same names. *)
  | POr of pattern list
  | PAs of pattern * string            (* p as x *)
  | PAnnot of pattern * typ            (* (p : t); the pattern `()` is (_ : unit) *)
type binop = Add | Sub | Mult | Div | Mod
           | FAdd | FSub | FMult | FDiv   (* Q16.16 fixed-point +. -. *. /. — surface syntax only, minted directly by the parser from the dotted operators; FAdd/FSub are scalar-identical to Add/Sub at every pass below knormal (see codegen_helpers.ml's op_str) *)
           | Eq | Neq | Lt | Leq | Gt | Geq | And | Or

(* Phase A: dynamic-heap pool tag. Lives in ast.ml (not cfg.ml) so that
   codegen_helpers — which is built before cfg.ml — can reference it. *)

(* Bitwise operators (surface only; desugar.ml lowers them). *)
type bitop = Land | Lor | Lxor | Lsl | Lsr | Asr

type expr =
  | Int of int
  | Float of float
  | Bool of bool
  | Char of int                            (* erase.ml makes it an Int *)
  | Str of string                          (* UTF-8 *)
  | Var of string
  | Selector of string
  | Coord of coord_part * coord_part * coord_part
  | Command of string
  | BinOp of binop * expr * expr
  | Let of string * expr * expr
  | If of expr * expr * expr
  | App of string * expr list
  | Seq of expr * expr
  | Array of expr list                     (* [| e1; e2; ...; eN |] — flat; nested becomes matrix in typing *)
  | Index1 of expr * expr                  (* a.(i); a matrix element is a.(i).(j) *)
  | IndexSet1 of expr * expr * expr        (* a.(i) <- v — unit-typed *)
  | FieldSet of expr * string * expr         (* r.x <- v — unit-typed *)
  | Unit                                   (* unit literal () *)
  | Ref of expr                            (* ref e — allocate cell *)
  | Deref of expr                          (* !r — read cell *)
  | RefSet of expr * expr                  (* r := e — write cell *)
  | For of string * expr * expr * expr     (* For(i, lo, hi, body) *)
  | Nil                                    (* [] : TList t — empty list literal *)
  | Cons of expr * expr                    (* h :: t — cons cell *)
  | Region of typ ref * expr               (* region (fun () -> body) — the [typ ref] is written by typing.ml and read by knormal.ml so the IR's IRegionExit can carry the return type the deep-copy walker dispatches on *)
  | Match of expr * (pattern * expr) list  (* Phase D: match e with | p -> e | ... *)
  | Tuple of expr list                     (* D7: (e1, e2, ...) — arity >= 2; allocates one {tag:0, f0...} objpool cell *)
  | Record of (string * expr) list         (* D8: { x = e; ... } — exact field set required, any order; same {tag:0, f0...} cell (decl order) *)
  | Field of expr * string                 (* D8: r.x — 3-cmd KFieldGet through the obj_f<k> macro getter *)
  (* Phase F: `fun (params) -> body` lambda EXPRESSION (distinct from the
     top-level `Fun` def, which already existed). v1 params are bare var
     binders, NOT patterns (§13.12 F1 sub-decision 1) — mirrors Fun's own
     param grammar exactly. for_lift.ml fully consumes every Lambda,
     replacing it with a Closure node before typing ever runs (§13.12 F1
     sub-decision 3) — so typing/knormal seeing a raw Lambda here is
     either for_lift's own degraded oracle call or a bug. *)
  | Lambda of (string * typ) list * expr
  (* Phase F: closure-conversion IR — the ONE uniform post-conversion
     form F3's escape analysis will consume (§13.12 F1 sub-decision 3).
     for_lift.ml lifts every Lambda's body to a synthetic top-level `Fun`
     helper (captures as leading params, exactly like a for-loop helper)
     and replaces the Lambda occurrence with `Closure(helper_name,
     captured_value_exprs)`. Typed as `TFun(own_param_types, ret_type)`
     by looking up the helper's signature and splitting off the leading
     `List.length captured_value_exprs` params as captures. knormal loudly
     rejects constructing one (lowering to a real {tag:-2,...} cell lands
     in F3/F4/F5) — same posture Phase D's D1 used for Match before D5. *)
  | Closure of string * expr list
  (* `when` guard. Only ever the direct body of a match arm
     (`p when g -> b` is the arm [(p, When (g, b))]); a failed guard falls
     through to the arms below. *)
  | When of expr * expr
  (* Juxtaposed application `f x y` with at least one argument, one that
     is not a plain `f(..)` call. partial_app.ml, which knows how many
     parameters each function has, turns it into App. *)
  | Apply of expr * expr list
  (* Local functions: `let g (x) = b in e` (false, one function) and
     `let rec f (..) = .. and g (..) = .. in e` (true). for_lift.ml turns
     each into a top-level helper taking its captures as leading
     parameters, so a call is a direct call, not a closure call. *)
  | LetFun of bool * local_fun list * expr
  (* `let a = e1 and b = e2 in e`: no right side sees the names bound here.
     alpha.ml, which gives every binder its own name, nests them. *)
  | LetAnd of let_binding list * expr
  (* `(e : t)`; `let x : t = e in b` is Let (x, Annot (e, t), b) with no
     Loc around the Annot. erase.ml removes it after typing. *)
  | Annot of expr * typ
  (* Surface forms desugar.ml rewrites away before alpha; only the
     parser, the formatter and warn.ml ever see one. *)
  | Sugar of sugar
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

(* name, params, return type, body *)
and local_fun = string * (string * typ) list * typ * expr

and let_binding =
  | BPat of pattern * expr
  | BFun of local_fun

and sugar =
  | IfThen of expr * expr                       (* if c then a *)
  | While of expr * expr                        (* while c do b done *)
  | Downto of string * expr * expr * expr       (* for i = hi downto lo do b done; both ends run *)
  | Update of expr * (string * expr) list       (* { r with f = e; ... } *)
  | Function of (pattern * expr) list           (* function p -> e | ... *)
  | Append of expr * expr                       (* a @ b *)
  | Concat of expr * expr                       (* a ^ b *)
  | Bit of bitop * expr * expr
  | Pipe of expr * expr   (* x |> f a, i.e. f a x *)
  | Lnot of expr
  | Operator of string                          (* ( + ), one of Desugar.operators *)
  | AppRight of expr * expr                     (* f @@ x *)
  | Assert of Srcloc.t * expr                   (* the position is part of the message, so it survives MCAML_NO_LOCS *)

type def =
  | Val of string * expr
  | Fun of string * (string * typ) list * typ * expr
  | TypeDecl of string * string list * constructor list (* Phase D: type t = A | B of int | ...; G4: param names in decl order, [] for non-parameterized decls (§13.11 decision 4) *)
  | RecordDecl of string * string list * (string * typ) list (* D8: type t = { x : int; ... } — name, type parameters, fields in decl order; no ctor_info entry *)
  | TypeAlias of string * string list * typ  (* type t = int; expanded by desugar.ml *)
  | Do of pattern * expr                     (* let () = e, let _ = e; desugar.ml gathers them into one function *)
  | TypeRec of def list                      (* type a = ... and b = ...: declarations that may mention each other *)

type program = def list

(* 4a: names of `pub let` definitions, in reverse parse order. Filled
   by the parser's actions, with the `pub` token's location; main.ml
   keeps those from the top-level file to form the entry set. *)
let pub_funs : (string * Srcloc.t) list ref = ref []

(* Names of top-level `let f x = ..` functions written without `rec`, as
   the parser's own strings (compare with ==). alpha.ml rejects a use of
   such a name in its own body. *)
let nonrec_funs : string list ref = ref []

(* (record type, field) for each field declared `mutable`. *)
let mutable_fields : (string * string) list ref = ref []

(* The parser's `let f = fun x -> ..` (or `function`): a [Fun] or local
   function whose one parameter has this name, whose return type is the
   type given to f, and whose body is the `fun`. desugar.ml takes the
   parameters out of it. *)
let value_param = "__value"

(* The parser's `[p; q]` as a pattern: this constructor with the elements
   as its arguments. desugar.ml makes it `p :: q :: []`. *)
let list_ctor = "[]"

(* Peel location wrappers off an expression (shallow: only the head). *)
let rec strip_loc (e : expr) : expr =
  match e with Loc (_, e) -> strip_loc e | e -> e

(* The rows of a matrix literal: an array of array literals of the same
   length, at least one, whose elements are not array literals. Any other
   array of arrays holds its rows as values. *)
let matrix_rows (elems : expr list) : expr list list option =
  let row e =
    match strip_loc e with
    | Array es
      when es <> [] && not (List.exists (fun e -> match strip_loc e with
             | Array _ -> true | _ -> false) es) -> Some es
    | _ -> None in
  match List.map row elems with
  | Some r :: _ as rows
    when List.for_all (function
           | Some r' -> List.compare_lengths r r' = 0 | None -> false) rows ->
      Some (List.filter_map Fun.id rows)
  | _ -> None

(* Run [f], attributing an error it raises to [e]'s own position: its
   [Loc], or the name itself for a variable. Other atoms have none, so
   the enclosing location applies. *)
let at_expr (e : expr) (f : unit -> 'a) : 'a =
  match e with
  | Loc (l, _) -> Srcloc.with_loc l f
  | Var x | App (x, _) -> Srcloc.at_name x f
  | _ -> f ()

(* The expression whose value [e] returns: past lets and sequences.
   Stops at the last one that has a position. *)
let rec tail_expr (e : expr) : expr =
  match strip_loc e with
  | Let (_, _, b) | Seq (_, b) ->
      (match tail_expr b with
       | Loc _ | Var _ as t -> t
       | _ -> e)
  | _ -> e

(* Direct subexpressions, in source order. *)
let sub_exprs (e : expr) : expr list =
  match e with
  | Int _ | Float _ | Bool _ | Char _ | Str _ | Var _ | Selector _ | Coord _
  | Command _ | Unit | Nil -> []
  | BinOp (_, a, b) | Seq (a, b) | Index1 (a, b) | Cons (a, b) | RefSet (a, b)
  | Let (_, a, b) | FieldSet (a, _, b) -> [a; b]
  | If (a, b, c) | IndexSet1 (a, b, c)
  | For (_, a, b, c) -> [a; b; c]
  | App (_, es) | Array es | Tuple es | Closure (_, es) -> es
  | Ref a | Deref a | Region (_, a) | Field (a, _) | Loc (_, a)
  | Lambda (_, a) -> [a]
  | Record fs -> List.map snd fs
  | Match (a, arms) -> a :: List.map snd arms
  | When (g, b) -> [g; b]
  | Apply (f, es) -> f :: es
  | LetFun (_, fs, b) -> List.map (fun (_, _, _, b) -> b) fs @ [b]
  | LetAnd (bs, b) ->
      List.map (function BPat (_, e) | BFun (_, _, _, e) -> e) bs @ [b]
  | Annot (a, _) -> [a]
  | Sugar s ->
      (match s with
       | IfThen (a, b) | While (a, b) | Append (a, b) | Concat (a, b)
       | Bit (_, a, b)
       | Pipe (a, b) | AppRight (a, b) -> [a; b]
       | Downto (_, a, b, c) -> [a; b; c]
       | Update (a, fs) -> a :: List.map snd fs
       | Function arms -> List.map snd arms
       | Lnot a | Assert (_, a) -> [a]
       | Operator _ -> [])

(* Every subexpression satisfying [p] with its location, preorder. *)
let find_locs (p : expr -> bool) (e : expr) : (expr * Srcloc.t option) list =
  let rec go loc e =
    match e with
    | Loc (l, e) -> go (Some l) e
    | e ->
        (if p e then [(e, loc)] else [])
        @ List.concat_map (go loc) (sub_exprs e)
  in
  go None e

(* Names a pattern binds, in order; an or-pattern's first alternative
   speaks for all (alpha checks that they agree). *)
let rec pattern_binders (p : pattern) : string list =
  match p with
  | PWild | PInt _ | PChar _ | PStr _ | PNil -> []
  | PVar x -> [x]
  | PCtor (_, ps) | PTuple ps -> List.concat_map pattern_binders ps
  | PRecord fs -> List.concat_map (fun (_, p) -> pattern_binders p) fs
  | PCons (a, b) -> pattern_binders a @ pattern_binders b
  | POr (p :: _) -> pattern_binders p
  | POr [] -> []
  | PAs (p, x) -> pattern_binders p @ [x]
  | PAnnot (p, _) -> pattern_binders p

(* The or-free patterns [p] stands for, in matching order. *)
let rec expand_or (p : pattern) : pattern list =
  let rec all = function
    | [] -> [[]]
    | p :: ps ->
        let rest = all ps in
        List.concat_map (fun q -> List.map (fun r -> q :: r) rest) (expand_or p)
  in
  match p with
  | PWild | PVar _ | PInt _ | PChar _ | PStr _ | PNil -> [p]
  | PCtor (c, ps) -> List.map (fun ps -> PCtor (c, ps)) (all ps)
  | PTuple ps -> List.map (fun ps -> PTuple ps) (all ps)
  | PRecord fs ->
      let names = List.map fst fs in
      List.map (fun ps -> PRecord (List.combine names ps)) (all (List.map snd fs))
  | PCons (a, b) ->
      List.concat_map (fun a -> List.map (fun b -> PCons (a, b)) (expand_or b))
        (expand_or a)
  | POr ps -> List.concat_map expand_or ps
  | PAs (p, x) -> List.map (fun p -> PAs (p, x)) (expand_or p)
  | PAnnot (p, t) -> List.map (fun p -> PAnnot (p, t)) (expand_or p)

(* [e] with [r] applied to its direct subexpressions and [pat] to its
   patterns. *)
let map_sub ?(pat = fun (p : pattern) -> p) (r : expr -> expr) (e : expr) : expr =
  match e with
  | Loc (l, e) -> Loc (l, r e)
  | Int _ | Float _ | Bool _ | Char _ | Str _ | Var _ | Selector _ | Coord _
  | Command _ | Unit | Nil -> e
  | BinOp (op, a, b) -> BinOp (op, r a, r b)
  | Let (x, a, b) -> Let (x, r a, r b)
  | If (c, a, b) -> If (r c, r a, r b)
  | App (f, es) -> App (f, List.map r es)
  | Seq (a, b) -> Seq (r a, r b)
  | Array es -> Array (List.map r es)
  | Index1 (a, i) -> Index1 (r a, r i)
  | IndexSet1 (a, i, v) -> IndexSet1 (r a, r i, r v)
  | FieldSet (a, f, v) -> FieldSet (r a, f, r v)
  | Ref a -> Ref (r a)
  | Deref a -> Deref (r a)
  | RefSet (a, b) -> RefSet (r a, r b)
  | For (i, lo, hi, b) -> For (i, r lo, r hi, r b)
  | Cons (a, b) -> Cons (r a, r b)
  | Region (tr, a) -> Region (tr, r a)
  | Match (s, arms) -> Match (r s, List.map (fun (p, b) -> (pat p, r b)) arms)
  | Tuple es -> Tuple (List.map r es)
  | Record fs -> Record (List.map (fun (f, v) -> (f, r v)) fs)
  | Field (a, f) -> Field (r a, f)
  | Lambda (ps, b) -> Lambda (ps, r b)
  | Closure (f, es) -> Closure (f, List.map r es)
  | When (g, b) -> When (r g, r b)
  | Apply (f, es) -> Apply (r f, List.map r es)
  | LetFun (rc, fs, b) ->
      LetFun (rc, List.map (fun (n, ps, t, b) -> (n, ps, t, r b)) fs, r b)
  | LetAnd (bs, b) ->
      LetAnd (List.map (function
        | BPat (p, e) -> BPat (pat p, r e)
        | BFun (n, ps, t, b) -> BFun (n, ps, t, r b)) bs, r b)
  | Annot (a, t) -> Annot (r a, t)
  | Sugar s ->
      Sugar
        (match s with
         | IfThen (a, b) -> IfThen (r a, r b)
         | While (a, b) -> While (r a, r b)
         | Append (a, b) -> Append (r a, r b)
         | Concat (a, b) -> Concat (r a, r b)
         | Pipe (a, b) -> Pipe (r a, r b)
         | Bit (op, a, b) -> Bit (op, r a, r b)
         | Downto (i, a, b, c) -> Downto (i, r a, r b, r c)
         | Update (a, fs) -> Update (r a, List.map (fun (f, v) -> (f, r v)) fs)
         | Function arms -> Function (List.map (fun (p, b) -> (pat p, r b)) arms)
         | Lnot a -> Lnot (r a)
         | Operator _ -> s
         | AppRight (a, b) -> AppRight (r a, r b)
         | Assert (l, a) -> Assert (l, r a))

(* Remove every location wrapper, recursively. *)
let rec strip_locs (e : expr) : expr =
  match e with
  | Loc (_, e) -> strip_locs e
  | e -> map_sub strip_locs e

let strip_locs_def (d : def) : def =
  match d with
  | Val (n, e) -> Val (n, strip_locs e)
  | Fun (n, ps, t, b) -> Fun (n, ps, t, strip_locs b)
  | Do (p, e) -> Do (p, strip_locs e)
  | TypeDecl _ | RecordDecl _ | TypeAlias _ | TypeRec _ -> d

let strip_positions_def (d : def) : def =
  let rec go e =
    match e with
    | Sugar (Assert (_, a)) -> Sugar (Assert (Srcloc.none, go a))
    | e -> map_sub go e in
  match strip_locs_def d with
  | Val (n, e) -> Val (n, go e)
  | Fun (n, ps, t, b) -> Fun (n, ps, t, go b)
  | Do (p, e) -> Do (p, go e)
  | d -> d
