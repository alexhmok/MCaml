%{
open Ast

(* Phase D: constructors are Capitalized, variables/wildcards are not.
   This is how a bare ID in pattern position disambiguates. *)
let is_ctor_name s =
  String.length s > 0 && s.[0] >= 'A' && s.[0] <= 'Z'

let pattern_of_id name =
  if name = "_" then PWild
  else if is_ctor_name name then PCtor (name, [])
  else PVar name

let ctor_pattern name ps =
  if not (is_ctor_name name) then
    failwith (Printf.sprintf
      "pattern %s ...: only constructors (Capitalized) can take \
       arguments in a pattern" name);
  PCtor (name, ps)

(* `unit -> t` is the type of `let f () = ..`, which takes nothing. *)
let fun_typ ps ret = TFun ((if ps = [ TUnit ] then [] else ps), ret)

let tuple_typ = function [t] -> t | ts -> TTuple ts

(* G4: TYVAR's lexeme keeps the leading quote ("'a"); strip it so stored
   param/TParam names are bare ("a") — §13.11 decision 3. *)
let strip_tyvar tv = String.sub tv 1 (String.length tv - 1)

(* Wrap a compound expression with its source location (diagnostics
   only; see Ast.Loc). Value atoms are never wrapped. *)
let at (p : Lexing.position) (e : expr) : expr = Loc (Srcloc.of_lexpos p, e)

let error_at (p : Lexing.position) msg =
  Srcloc.with_loc (Srcloc.of_lexpos p) (fun () -> failwith msg)

let mk_or a b =
  let alts = function POr ps -> ps | p -> [p] in
  POr (alts a @ alts b)

(* `type t = foo` parses as a one-constructor list; a lowercase name is
   no constructor, so it is an alias of type foo. *)
let type_decl name params ctors =
  match ctors with
  | [(c, [])] when not (is_ctor_name c) -> TypeAlias (name, params, TAdt (c, []))
  | _ -> TypeDecl (name, params, ctors)

let fresh () = TVar (ref None)

(* A parameter is a name or, in parentheses, any pattern that cannot
   fail; the latter is `__tup<i>`, taken apart at the start of the body.
   `()` alone means no parameter; next to others it is one of type unit. *)
let unit_param = "__unit"

let func ps body =
  let ps = List.mapi (fun i (p, t, pos) ->
    match p with
    | PVar x -> ((x, t), None)
    | PWild -> (("_", t), None)
    | p -> ((Printf.sprintf "__tup%d" i, t), Some (p, pos))) ps in
  let body =
    List.fold_right (fun ((x, _), p) body ->
      match p with
      | None -> body
      | Some (p, pos) -> at pos (Match (Var x, [ (p, body) ]))) ps body in
  match List.map fst ps with
  | [ (n, TUnit) ] when n == unit_param -> ([], body)
  | ps -> (ps, body)

%}

/* Tokens */
%token <int> INT
%token <float> FLOAT
%token <string> ID
%token <string> STRING
%token <string> SELECTOR
%token <string> TYVAR

/* Keywords */
%token LET IN IF THEN ELSE FUN VAL CMD PUB
%token TRUE FALSE PIPE
%token REF FOR TO DO DONE
%token BANG COLEQ LARROW

/* Symbols */
%token LPAREN RPAREN LBRACE RBRACE COMMA COLON SEMICOLON
%token DOT
%token EQUAL PLUS MINUS TIMES DIV PERCENT LT GT LEQ GEQ NEQ AND OR
%token PLUSDOT MINUSDOT TIMESDOT DIVDOT
%token TILDE CARET EOF
%token LBAR RBAR LBRACK RBRACK
%token CONS
%token REGION ARROW
%token TYPE MATCH WITH OF BAR
%token ANDKW REC WHEN AS FUNCTION WHILE DOWNTO BEGIN END AT LNOT
%token <Ast.bitop> BITOP SHIFTOP

/* Virtual precedence marker used to lower seq_expr reduction below operators */
%token BELOW_SEMI
/* Phase D: virtual marker so a nested match greedily takes trailing
   `| arm`s (shift beats reducing the inner match_arms list) — same
   trick as BELOW_SEMI, OCaml semantics. */
%token BELOW_BAR

/* Types */
%token T_INT T_FLOAT T_BOOL T_UNIT T_SEL T_POS
%token T_ARR T_MAT T_LIST T_ARRAY

/* Return Types */
%type <Ast.program> prog
%type <Ast.def list> definition
%type <Ast.def list> let_funs
%type <Ast.def list> let_definition
%type <Ast.def list> pub_definition
%type <Ast.def> let_fun
%type <Ast.expr> simple
%type <Ast.expr list> args
%type <Ast.expr> pipe_target
%type <(Ast.pattern * Ast.typ * Lexing.position) list> params
%type <Ast.pattern * Ast.typ * Lexing.position> param
%type <Ast.def> type_binding
%type <Ast.def list> type_bindings
%type <Ast.typ> alias_typ
%type <Ast.typ> typ_atom_nonid
%type <Ast.local_fun> local_fun
%type <Ast.local_fun list> local_funs
%type <Ast.pattern> or_pattern
%type <Ast.pattern> cons_pattern
%type <unit> old_fun
%type <Ast.def list> list_definition
%type <Ast.expr> expr
%type <Ast.expr> seq_expr
%type <Ast.coord_part> coord_part
%type <Ast.typ> typ
%type <Ast.typ> typ_atom
%type <Ast.typ list> star_typ_list
%type <Ast.typ list> typ_comma_list
%type <string list> tyvar_comma_list
%type <Ast.binop> binop
%type <Ast.expr list> nonempty_arg_list
%type <Ast.expr list> expr_semi_list
%type <Ast.expr list> nonempty_expr_semi_list
%type <Ast.pattern> pattern
%type <Ast.pattern> atom_pattern
%type <Ast.pattern> app_pattern
%type <Ast.typ list * Ast.typ> arrows
%type <unit> old_arrow
%type <Ast.pattern list> pattern_comma_list
%type <(Ast.pattern * Ast.expr) list> match_arms
%type <Ast.pattern * Ast.expr> match_arm
%type <Ast.constructor list> ctor_list
%type <Ast.constructor> ctor
%type <Ast.typ list> ctor_typs
%type <(string * Ast.typ) list> record_field_decls
%type <(string * Ast.expr) list> record_field_exprs
%type <(string * Ast.pattern) list> record_field_pats

/* Precedence */
%nonassoc BELOW_SEMI
%right SEMICOLON
%nonassoc BELOW_BAR
%left BAR
/* `if a then b` without else: ELSE still attaches to the nearest if. */
%nonassoc THEN
%nonassoc ELSE
%right COLEQ LARROW
%left OR
%left AND
%left EQUAL NEQ LT GT LEQ GEQ PIPE
%right AT
%right CONS
%left PLUS MINUS PLUSDOT MINUSDOT
%left TIMES DIV PERCENT TIMESDOT DIVDOT BITOP
%right SHIFTOP
%left DOT
/* `!r.x` is `(!r).x`, as in OCaml. */
%nonassoc BANG

%start prog

%%

prog:
  | definitions = list_definition EOF { definitions }

list_definition:
  | { [] }
  | ds = definition rest = list_definition { ds @ rest }

(* `fun f(x) = ..`, the definition syntax before MCaml took OCaml's. *)
old_fun:
  | FUN name = ID
    { error_at $startpos(name)
        (Printf.sprintf "definitions start with `let`: write `let %s x y = ..` \
           (tools/to_ocaml_syntax.py converts old code)" name) }

params:
  | p = param { [p] }
  | p = param rest = params { p :: rest }

param:
  | name = ID { (pattern_of_id name, fresh (), $startpos) }
  | LPAREN RPAREN { (PVar unit_param, TUnit, $startpos) }
  | LPAREN p = pattern RPAREN { (p, fresh (), $startpos) }
  | LPAREN p = pattern COLON t = typ RPAREN { (p, t, $startpos) }
  | LPAREN p = pattern COMMA ps = pattern_comma_list RPAREN
    { (PTuple (p :: ps), fresh (), $startpos) }
  | LPAREN p = pattern COMMA ps = pattern_comma_list COLON t = typ RPAREN
    { (PTuple (p :: ps), t, $startpos) }
  | LBRACE fields = record_field_pats RBRACE
    { (PRecord fields, fresh (), $startpos) }
  | LPAREN pattern COLON typ COMMA
    { error_at $startpos "write one parameter per pair of parentheses: \
        `f (a : int) (b : int)`" }

let_fun:
  | name = ID ps = params COLON ret = typ EQUAL body = seq_expr
    { let (ps, body) = func ps body in Fun (name, ps, ret, body) }
  | name = ID ps = params EQUAL body = seq_expr
    { let (ps, body) = func ps body in Fun (name, ps, fresh (), body) }

let_funs:
  | d = let_fun { [d] }
  | d = let_fun ANDKW rest = let_funs { d :: rest }

let_definition:
  | LET d = let_fun
    { (match d with
       | Fun (name, _, _, _) -> nonrec_funs := name :: !nonrec_funs
       | _ -> ());
      [d] }
  | LET REC ds = let_funs { ds }
  | LET name = ID EQUAL e = seq_expr { [Val (name, e)] }

definition:
  | VAL name = ID
    { error_at $startpos(name)
        (Printf.sprintf "write `let %s = ..` instead of `val %s = ..`" name name) }
  | old_fun { [] }
  | ds = let_definition { ds }
  /* 4a: `pub let` marks an entry point. Any `pub` in the top-level file
     turns on dead-function elimination (see dfe.ml; main.ml ignores
     `pub` in included files); the AST is unchanged, the name and the
     `pub` location are recorded in Ast.pub_funs. */
  | PUB ds = pub_definition
    { List.iter (function
       | Fun (name, _, _, _) ->
           Ast.pub_funs := (name, Srcloc.of_lexpos $startpos) :: !Ast.pub_funs
       | _ -> ()) ds;
      ds }
  | TYPE ds = type_bindings
    { match ds with [d] -> [d] | ds -> [TypeRec ds] }

pub_definition:
  | old_fun { [] }
  | ds = let_definition { ds }

type_bindings:
  | d = type_binding { [d] }
  | d = type_binding ANDKW rest = type_bindings { d :: rest }

type_binding:
  | ps = type_params name = ID EQUAL opt_bar ctors = ctor_list
    { type_decl name ps ctors }
  | ps = type_params name = ID EQUAL t = alias_typ
    { TypeAlias (name, ps, t) }
  /* D8: record declaration. Fields in decl order; registration and
     the global-field-namespace check live in typing.ml. */
  | name = ID EQUAL LBRACE fields = record_field_decls RBRACE
    { RecordDecl(name, fields) }

/* G4/G4b: `'a`, `('a, 'b)` or nothing. Duplicate names are rejected in
   typing (register_type_decl). */
%inline type_params:
  | { [] }
  | tv = TYVAR { [strip_tyvar tv] }
  | LPAREN tvs = tyvar_comma_list RPAREN { List.map strip_tyvar tvs }

/* The right side of an alias: any type but a lone name, which reaches
   type_decl through ctor_list instead (`type t = foo`). */
alias_typ:
  | t = typ_atom_nonid { t }
  | t = typ_atom TIMES ts = star_typ_list { TTuple (t :: ts) }
  | t = star_typ_list ARROW rest = arrows
      { let (ps, ret) = rest in fun_typ (tuple_typ t :: ps) ret }
  | old_arrow { TUnit }

record_field_decls:
  | f = ID COLON t = typ { [(f, t)] }
  | f = ID COLON t = typ SEMICOLON rest = record_field_decls { (f, t) :: rest }

%inline opt_bar:
  | { () }
  | BAR { () }

ctor_list:
  | c = ctor { [c] }
  | c = ctor BAR rest = ctor_list { c :: rest }

ctor:
  | name = ID { (name, []) }
  | name = ID OF ts = ctor_typs { (name, ts) }

/* D7: ctor fields split on TIMES at the top level (OCaml's rule), so
   `of int * t` stays TWO fields and a tuple-typed field must be
   parenthesized: `of (int * int) * t`. This is why the elements are
   typ_atom, not typ. */
ctor_typs:
  | t = typ_atom { [t] }
  | t = typ_atom TIMES rest = ctor_typs { t :: rest }

/* D7: `int * int` is a tuple type. One TIMES-free atom collapses to
   itself; two or more become TTuple.
   Phase F: `t -> r` / `() -> r` arrow-type ANNOTATION syntax (distinct
   from the Lambda EXPRESSION grammar above, which needs no arrow
   surface syntax at all since a lambda's own type is inferred).
   G4b: the n-ary form `(t1, t2) -> r` and multi-arg type application
   `(t1, t2) name` joined via [typ_comma_list]. F1's session notes
   claimed the shared `LPAREN typ` prefix with the grouping atom could
   not be LALR(1)-disambiguated; that was wrong — the decision point is
   COMMA vs RPAREN, one token, and menhir left-factors the prefix with
   zero conflicts (verified by running menhir on this exact grammar,
   2026-07-11). */
typ:
  | t = arrows { match t with ([], t) -> t | (ps, ret) -> fun_typ ps ret }

/* `a -> b -> c` is the type of a function of two arguments, `let f x y`;
   one that returns a function is written `a -> (b -> c)`. */
arrows:
  | ts = star_typ_list { ([], tuple_typ ts) }
  | t = star_typ_list ARROW rest = arrows
      { let (ps, ret) = rest in (tuple_typ t :: ps, ret) }
  | old_arrow { ([], TUnit) }

old_arrow:
  | LPAREN RPAREN ARROW { error_at $startpos "write `unit -> t` instead of `() -> t`" }
  | LPAREN typ COMMA typ_comma_list RPAREN ARROW
      { error_at $startpos "write `a -> b -> t` instead of `(a, b) -> t`" }

typ_comma_list:
  | t = typ { [t] }
  | t = typ COMMA rest = typ_comma_list { t :: rest }

/* G4b: `('a, 'b)` decl-side param list. */
tyvar_comma_list:
  | tv = TYVAR { [tv] }
  | tv = TYVAR COMMA rest = tyvar_comma_list { tv :: rest }

star_typ_list:
  | t = typ_atom { [t] }
  | t = typ_atom TIMES rest = star_typ_list { t :: rest }

typ_atom:
  | name = ID { TAdt (name, []) }   /* Phase D: nominal reference to a declared ADT; existence checked in typing */
  | t = typ_atom_nonid { t }

typ_atom_nonid:
  | T_INT { TInt }
  | T_FLOAT { TFloat }
  | T_BOOL { TBool }
  | T_UNIT { TUnit }
  | T_SEL { TSelector }
  | T_POS { TPos }
  | T_ARR LBRACK T_INT COMMA n = INT RBRACK { TArrStatic(TInt, n) }
  | T_ARR LBRACK T_FLOAT COMMA n = INT RBRACK { TArrStatic(TFloat, n) }
  | T_MAT LBRACK T_INT COMMA m = INT COMMA n = INT RBRACK { TMat(TInt, m, n) }
  | T_MAT LBRACK T_FLOAT COMMA m = INT COMMA n = INT RBRACK { TMat(TFloat, m, n) }
  | T_LIST { TList TInt }
  | t = typ_atom REF
    { match t with
      | TInt | TBool -> TRef t
      | _ -> error_at $startpos "only `int ref` and `bool ref` can be written as types" }
  | REF T_INT { error_at $startpos "write `int ref` instead of `ref int`" }
  | REF T_BOOL { error_at $startpos "write `bool ref` instead of `ref bool`" }
  | LPAREN t = typ RPAREN { t }   /* D7: grouping, e.g. a tuple-typed ctor field `of (int * int) * t` */
  /* G4: postfix type application, e.g. `int option`, `int option
     option`, `(int * int) option`. Left-recursive on typ_atom so it
     composes with LPAREN-grouping and nests for free. */
  | t = typ_atom name = ID { TAdt (name, [t]) }
  /* G4b: multi-arg type application `(int, bool) either`. Shares its
     LPAREN prefix with the grouping atom above; disambiguated at
     COMMA vs RPAREN (one token — zero menhir conflicts). */
  | LPAREN t = typ COMMA rest = typ_comma_list RPAREN name = ID
      { TAdt (name, t :: rest) }
  /* G4/decision 5: `list` joins the postfix grammar (`float list`,
     `t list`); the bare T_LIST keyword above stays `int list` for
     back-compat. */
  | t = typ_atom T_LIST { TList t }
  | t = typ_atom T_ARRAY { TArray t }
  /* G4: decl-side type variable reference inside a ctor/record/param
     field type, e.g. `Some of 'a`. Legality (bound by the enclosing
     decl's own param list) is checked in typing.ml, not here. */
  | v = TYVAR { TParam (strip_tyvar v) }

seq_expr:
  | e = expr %prec BELOW_SEMI { e }
  | e1 = expr SEMICOLON e2 = seq_expr { Seq(e1, e2) }

(* What can stand as an argument, and be applied, without parentheses. *)
simple:
  | i = INT { Int i }
  | f = FLOAT { Float f }
  | TRUE { Bool true }
  | FALSE { Bool false }
  | s = STRING { Str s }
  | id = ID { Var id }
  | LPAREN RPAREN { Unit }
  | LPAREN e = seq_expr RPAREN { e }
  | LPAREN e = expr COMMA rest = nonempty_arg_list RPAREN { at $startpos (Tuple (e :: rest)) }
  /* begin/end are parentheses, as in OCaml. */
  | BEGIN e = seq_expr END { e }
  | BEGIN END { Unit }
  /* D8: record literal and field access. */
  | LBRACE fields = record_field_exprs RBRACE { at $startpos (Record fields) }
  | LBRACE e = simple WITH fields = record_field_exprs RBRACE
    { at $startpos (Sugar (Update(e, fields))) }
  | e = simple DOT field = ID { at $startpos(field) (Field(e, field)) }
  | BANG e = simple %prec BANG { at $startpos (Deref e) }
  /* Float negation; like `!`, it takes the simple expression after it. */
  | TILDE MINUSDOT e = simple %prec BANG { at $startpos (BinOp(FSub, Float 0.0, e)) }
  | LBAR elems = expr_semi_list RBAR { at $startpos (Array elems) }
  | LBRACK RBRACK { Nil }
  | LBRACK elems = nonempty_expr_semi_list RBRACK
      { at $startpos (List.fold_right (fun h t -> Cons(h, t)) elems Nil) }
  | e = simple DOT LPAREN i = seq_expr RPAREN { at $startpos($2) (Index1(e, i)) }

args:
  | a = simple { [a] }
  | a = simple rest = args { a :: rest }

/* `x |> f a b`, `x |> r.f` */
pipe_target:
  | f = simple { f }
  | f = simple a = args { at $startpos (Apply (f, a)) }

expr:
  | e = simple { e }
  | f = simple a = args { at $startpos (Apply (f, a)) }
  | sel = SELECTOR { Selector sel }

  | LT x = coord_part COMMA y = coord_part COMMA z = coord_part GT
    { Coord(x, y, z) }

  /* UPDATED: Takes a string literal "say hi" instead of { say hi } */
  | CMD s = STRING { at $startpos (Command s) }

  | e1 = expr op = binop e2 = expr { at $startpos(op) (BinOp(op, e1, e2)) }
  | e1 = expr AT e2 = expr { at $startpos($2) (Sugar (Append(e1, e2))) }
  | e1 = expr op = BITOP e2 = expr { at $startpos(op) (Sugar (Bit(op, e1, e2))) }
  | e1 = expr op = SHIFTOP e2 = expr { at $startpos(op) (Sugar (Bit(op, e1, e2))) }
  | LNOT e = simple { at $startpos (Sugar (Lnot e)) }
  | e1 = expr CONS e2 = expr { at $startpos($2) (Cons(e1, e2)) }

  | LET x = ID EQUAL e1 = seq_expr IN e2 = seq_expr { at $startpos (Let(x, e1, e2)) }
  /* D7: destructuring let — parse-time sugar for a one-arm match.
     Tuple patterns only (records destructure via match). Typing's
     exhaustiveness check rejects a refutable pattern here (e.g.
     `let (0, b) = e`) exactly as it would a one-arm match. */
  | LET LPAREN p = pattern COMMA ps = pattern_comma_list RPAREN EQUAL e1 = seq_expr IN e2 = seq_expr
      { at $startpos (Match(e1, [ (PTuple (p :: ps), e2) ])) }
  | LET f = local_fun IN e2 = seq_expr { at $startpos (LetFun(false, [f], e2)) }
  | LET REC fs = local_funs IN e2 = seq_expr { at $startpos (LetFun(true, fs, e2)) }
  | IF cond = expr THEN e1 = expr %prec THEN { at $startpos (Sugar (IfThen(cond, e1))) }
  | IF cond = expr THEN e1 = expr ELSE e2 = expr { at $startpos (If(cond, e1, e2)) }

  /* `x |> f a` is `f a x`. */
  | arg = expr PIPE target = pipe_target
    { at $startpos(target)
        (Sugar (Pipe (arg, target))) }

  | REF e = simple { at $startpos (Ref e) }
  /* Unary integer negation. Literal operands fold in place so `-1` /
     `-1.5` stay literals; anything else desugars to `0 - e` (int-only,
     like OCaml's prefix `-`; floats use ~-.). `-f x` is `-(f x)`, `-x * y` is `(-x) * y`, `-a.(i)` negates the element.
     Pattern and coord positions don't build through expr, so they get
     their own MINUS cases below. */
  | MINUS e = expr %prec BANG
    { match e with
      | Int i -> Int (-i)
      | Float f -> Float (-.f)
      | e -> at $startpos (BinOp(Sub, Int 0, e)) }
  | e1 = expr COLEQ e2 = expr { at $startpos($2) (RefSet(e1, e2)) }
  | e1 = expr LARROW e2 = expr
    { match strip_loc e1 with
      | Index1 (a, i) -> at $startpos($2) (IndexSet1(a, i, e2))
      | _ -> error_at $startpos($2)
               "only an array element can stand left of `<-` (a.(i) <- v); \
                a ref is written with r := v" }
  | FOR i = ID EQUAL lo = expr TO hi = expr DO body = seq_expr DONE { at $startpos (For(i, lo, hi, body)) }

  | FOR i = ID EQUAL hi = expr DOWNTO lo = expr DO body = seq_expr DONE
    { at $startpos (Sugar (Downto(i, hi, lo, body))) }
  | WHILE cond = seq_expr DO body = seq_expr DONE { at $startpos (Sugar (While(cond, body))) }

  | REGION LPAREN FUN LPAREN RPAREN ARROW body = seq_expr RPAREN { at $startpos (Region (ref TUnit, body)) }

  /* Phase F: lambda expression. Mirrors Fun's own production exactly,
     sharing `params`. Body sits at `expr` (not seq_expr), same reason match_arm's
     body does: a trailing "; e2" after the lambda sequences with
     whatever follows instead of being swallowed into the body.
     Region's own literal REGION LPAREN FUN LPAREN RPAREN ARROW ...
     production above is a fully separate token sequence that never
     builds through `expr`, so this rule cannot interact with it.
     %prec BELOW_BAR is required here for the same reason match_arm
     carries it: ARROW has no declared precedence, so without this the
     reduce action of THIS rule is unresolved against a shift of any
     following operator token (PLUS, CONS, ...) - menhir silently
     defaults to shift, producing 18 shift/reduce conflicts. Pinning
     the reduce action below every operator's precedence makes the
     body extend greedily and removes every conflict (confirmed by
     re-running menhir after adding this). */
  | FUN params = params ARROW body = expr %prec BELOW_BAR
    { let (ps, body) = func params body in at $startpos (Lambda (ps, body)) }

  | MATCH e = seq_expr WITH opt_bar arms = match_arms { at $startpos (Match(e, arms)) }
  | FUNCTION opt_bar arms = match_arms { at $startpos (Sugar (Function arms)) }

local_fun:
  | name = ID params = params COLON ret = typ EQUAL body = seq_expr
    { let (ps, body) = func params body in (name, ps, ret, body) }
  | name = ID params = params EQUAL body = seq_expr
    { let (ps, body) = func params body in (name, ps, fresh (), body) }

local_funs:
  | f = local_fun { [f] }
  | f = local_fun ANDKW rest = local_funs { f :: rest }

match_arms:
  | a = match_arm %prec BELOW_BAR { [a] }
  | a = match_arm BAR rest = match_arms { a :: rest }

match_arm:
  /* %prec BELOW_BAR sinks this rule below every operator token, so an
     arm body extends greedily: `p -> e * 2` keeps `* 2` in the body
     (shift) instead of reducing the arm and making the whole match the
     left operand. Same resolution gives trailing `| arm`s to the
     innermost match. */
  | p = pattern ARROW body = expr %prec BELOW_BAR { (p, body) }
  | p = pattern WHEN g = expr ARROW body = expr %prec BELOW_BAR { (p, When(g, body)) }

/* D6: `::` in pattern position. A layered grammar (atom / cons chain)
   gives right associativity without touching the expr-level %right CONS
   declaration — pattern position is disjoint from expr position (only
   after `with` / `|`), so no conflict with expr `::` and no BELOW_BAR
   interaction: the CONS token inside a pattern is consumed before ARROW
   is ever seen. */
/* OCaml's layering: `as` loosest, then `|`, then `::`. */
pattern:
  | p = or_pattern { p }
  | p = pattern AS x = ID
      { if is_ctor_name x || x = "_" then
          Srcloc.at_name x (fun () -> failwith (Printf.sprintf
            "pattern ... as %s: expected a variable name" x));
        PAs(p, x) }

or_pattern:
  | p = cons_pattern { p }
  | p = or_pattern BAR q = cons_pattern { mk_or p q }

cons_pattern:
  | p = app_pattern CONS rest = cons_pattern { PCons(p, rest) }
  | p = app_pattern { p }

/* `Some n`, `Node (l, v, r)`. The argument is one pattern here;
   desugar.ml, which knows the constructor, spreads a tuple over several
   fields. */
app_pattern:
  | p = atom_pattern { p }
  | c = ID p = atom_pattern { ctor_pattern c [p] }

atom_pattern:
  | i = INT { PInt i }
  | MINUS i = INT { PInt (-i) }
  | name = ID { pattern_of_id name }
  | LBRACK RBRACK { PNil }
  | LPAREN p = pattern RPAREN { p }
  /* D7: tuple pattern — (p1, p2, ...). One-element parens stay
     grouping (the arm above). */
  | LPAREN p = pattern COMMA ps = pattern_comma_list RPAREN { PTuple (p :: ps) }
  /* D8: record pattern — fields permutable and omittable (missing =
     PWild; resolution against the decl is typing's job). */
  | LBRACE fields = record_field_pats RBRACE { PRecord fields }

pattern_comma_list:
  | p = pattern { [p] }
  | p = pattern COMMA rest = pattern_comma_list { p :: rest }

record_field_exprs:
  | f = ID EQUAL e = expr { [(f, e)] }
  | f = ID EQUAL e = expr SEMICOLON rest = record_field_exprs { (f, e) :: rest }

record_field_pats:
  | f = ID EQUAL p = pattern { [(f, p)] }
  | f = ID EQUAL p = pattern SEMICOLON rest = record_field_pats { (f, p) :: rest }

expr_semi_list:
  | { [] }
  | l = nonempty_expr_semi_list { l }

nonempty_expr_semi_list:
  | e = expr { [e] }
  | e = expr SEMICOLON rest = nonempty_expr_semi_list { e :: rest }

nonempty_arg_list:
  | e = expr { [e] }
  | e = expr COMMA rest = nonempty_arg_list { e :: rest }

coord_part:
  | f = FLOAT { Abs f }
  | i = INT   { Abs (float_of_int i) }
  | MINUS f = FLOAT { Abs (-.f) }
  | MINUS i = INT   { Abs (float_of_int (-i)) }
  | TILDE     { Rel None }
  | TILDE f = FLOAT { Rel (Some f) }
  | TILDE i = INT   { Rel (Some (float_of_int i)) }
  | TILDE MINUS f = FLOAT { Rel (Some (-.f)) }
  | TILDE MINUS i = INT   { Rel (Some (float_of_int (-i))) }
  | CARET     { Local None }
  | CARET f = FLOAT { Local (Some f) }
  | CARET i = INT   { Local (Some (float_of_int i)) }
  | CARET MINUS f = FLOAT { Local (Some (-.f)) }
  | CARET MINUS i = INT   { Local (Some (float_of_int (-i))) }

%inline binop:
  | PLUS { Add } | MINUS { Sub } | TIMES { Mult } | DIV { Div } | PERCENT { Mod }
  | PLUSDOT { FAdd } | MINUSDOT { FSub } | TIMESDOT { FMult } | DIVDOT { FDiv }
  | EQUAL { Eq } | NEQ { Neq } | LT { Lt } | GT { Gt } | LEQ { Leq } | GEQ { Geq }
  | AND { And } | OR { Or }