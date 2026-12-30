(* mcfmt.ml — source formatter for MCaml (PRODUCTION_PLAN 6f).

   Pipeline: blank out `include` directive lines (kept as top-level
   items) → lex + parse with the ordinary Lexer/Parser while recording
   every token and, through Lexer's comment side channel, every comment
   → pretty-print the AST → re-attach comments.

   The printer works on the parser's own AST, so the output re-parses
   to the same program (Ast.strip_locs-equal) by construction of the
   precedence rules below; `verify` checks that, idempotence, and that
   no comment is lost. Locations are used only to recover surface
   choices the AST erases (unary vs binary minus,
   destructuring let) and to place comments; an AST without locations
   (tests) prints in a canonical form.

   Style (matches scripts/ and lib/): 2-space indentation, 80 columns;
   `let … in` always ends its line and the body follows on the next;
   top-level statement sequences put one statement per line; blank
   lines between statements/definitions are kept (collapsed to one);
   `if c then a else b` stays on one line when it fits, otherwise
   `then`/`else` branches go on their own indented lines and multi-
   statement branches use `then (` … `) else (` … `)` blocks; match
   arms start with `| ` at the match's column, a broken arm body is
   indented 4; a function body that fits stays on the header line.

   Comments: a comment is re-attached at the next line-break point
   whose item starts after it (a statement, let body, branch, match
   arm, element, definition). A comment that had code before it on its
   line stays at the end of the line before that break; every other
   comment is printed on its own line before the item. A comment inside
   an expression printed on one line therefore moves to the next break
   point, never disappears. *)

open Ast
open Parser

(* ------------------------------------------------------------------ *)
(* Documents (Wadler-style, with forced-break tracking).               *)

type doc =
  | Empty
  | Text of string
  | Cat of doc * doc * bool
  | Line of string               (* flat: the string; broken: newline *)
  | IfBreak of string * string   (* broken text, flat text *)
  | Hard                         (* always a newline *)
  | Nest of int * doc * bool
  | Group of doc * bool
  | Fill of doc list * bool      (* items separated by a space or a newline *)

let hard_of = function
  | Empty | Text _ | Line _ | IfBreak _ -> false
  | Hard -> true
  | Cat (_, _, h) | Nest (_, _, h) | Group (_, h) | Fill (_, h) -> h

let ( ^^ ) a b =
  match a, b with
  | Empty, d | d, Empty -> d
  | _ -> Cat (a, b, hard_of a || hard_of b)

let text s = if s = "" then Empty else Text s
let nest n d = Nest (n, d, hard_of d)
let group d = Group (d, hard_of d)
let line = Line " "
let soft = Line ""
let fill ds = Fill (ds, List.exists hard_of ds)
let concat ds = List.fold_left ( ^^ ) Empty ds

let rec join sep = function
  | [] -> Empty
  | [d] -> d
  | d :: ds -> d ^^ sep ^^ join sep ds

type mode = Flat | Break

let has_newline s = String.contains s '\n'

let render ?(width = 80) (d : doc) : string =
  let b = Buffer.create 4096 in
  let col = ref 0 in
  let pend = ref (-1) in
  let emit s =
    if s <> "" then begin
      if !pend >= 0 then begin
        Buffer.add_string b (String.make !pend ' ');
        col := !pend;
        pend := -1
      end;
      Buffer.add_string b s;
      match String.rindex_opt s '\n' with
      | Some k -> col := String.length s - k - 1
      | None -> col := !col + String.length s
    end
  in
  let cur_col () = if !pend >= 0 then !pend else !col in
  let newline i =
    Buffer.add_char b '\n';
    col := 0;
    pend := i
  in
  let rec fits w = function
    | _ when w < 0 -> false
    | [] -> true
    | (i, m, d) :: z -> (
        match d with
        | Empty -> fits w z
        | Text s ->
            if has_newline s then
              String.index s '\n' <= w
            else fits (w - String.length s) z
        | Cat (a, c, _) -> fits w ((i, m, a) :: (i, m, c) :: z)
        | Nest (j, a, _) -> fits w ((i + j, m, a) :: z)
        | Line s -> if m = Flat then fits (w - String.length s) z else true
        | IfBreak (bs, fs) ->
            if m = Flat then fits (w - String.length fs) z
            else fits (w - String.length bs) z
        | Hard -> true
        | Group (a, h) -> fits w ((i, (if h then Break else Flat), a) :: z)
        | Fill (ds, h) ->
            let m' = if h then Break else m in
            fits w ((i, m', join line ds) :: z))
  in
  let rec go = function
    | [] -> ()
    | (i, m, d) :: z -> (
        match d with
        | Empty -> go z
        | Text s -> emit s; go z
        | Cat (a, c, _) -> go ((i, m, a) :: (i, m, c) :: z)
        | Nest (j, a, _) -> go ((i + j, m, a) :: z)
        | Line s -> if m = Flat then emit s else newline i; go z
        | IfBreak (bs, fs) -> emit (if m = Flat then fs else bs); go z
        | Hard -> newline i; go z
        | Group (a, h) ->
            if m = Flat then go ((i, Flat, a) :: z)
            else if (not h) && fits (width - cur_col ()) ((i, Flat, a) :: z) then
              go ((i, Flat, a) :: z)
            else go ((i, Break, a) :: z)
        | Fill (ds, _) ->
            if m = Flat then go ((i, Flat, join line ds) :: z)
            else begin
              List.iteri
                (fun k item ->
                  if k > 0 then begin
                    if (not (hard_of item))
                       && fits (width - cur_col ()) [ (i, Flat, Text " " ^^ item) ]
                    then (emit " "; go [ (i, Flat, item) ])
                    else (newline i; go [ (i, Break, group item) ])
                  end
                  else go [ (i, Break, group item) ])
                ds;
              go z
            end)
  in
  go [ (0, Break, d) ];
  Buffer.contents b

(* ------------------------------------------------------------------ *)
(* Source context: tokens, comments, positions.                        *)

type comment = {
  c_start : int;
  c_text : string;
  trailing : bool;    (* code precedes it on its line *)
  directive : bool;   (* an `include` line, not a comment *)
}

type cx = {
  src : string;                        (* original text *)
  toks : (token * int) array;          (* token, start offset *)
  tok_at : (int, int) Hashtbl.t;       (* start offset -> token index *)
  roles : int array;                   (* per token: see [token_roles] *)
  line_starts : int array;
  mutable pending : comment list;      (* sorted by c_start *)
}

let empty_cx () =
  { src = ""; toks = [||]; tok_at = Hashtbl.create 1; roles = [||]; line_starts = [| 0 |];
    pending = [] }

(* Line starts as the lexer counts lines: '\n', '\r' and "\r\n". *)
let compute_line_starts (s : string) : int array =
  let acc = ref [ 0 ] in
  let n = String.length s in
  let i = ref 0 in
  while !i < n do
    (match s.[!i] with
     | '\n' -> acc := (!i + 1) :: !acc
     | '\r' ->
         if !i + 1 < n && s.[!i + 1] = '\n' then incr i;
         acc := (!i + 1) :: !acc
     | _ -> ());
    incr i
  done;
  Array.of_list (List.rev !acc)

let offset_of_loc cx (l : Srcloc.t) : int option =
  if Array.length cx.toks = 0 then None
  else if l.Srcloc.line < 1 || l.Srcloc.line > Array.length cx.line_starts then
    None
  else Some (cx.line_starts.(l.Srcloc.line - 1) + l.Srcloc.col - 1)

let tok_index cx off = Hashtbl.find_opt cx.tok_at off
let tok cx k =
  if k >= 0 && k < Array.length cx.toks then Some (fst cx.toks.(k)) else None
let tok_start cx k =
  if k >= 0 && k < Array.length cx.toks then Some (snd cx.toks.(k)) else None

(* 1 for a token that opens a nested construct, -1 for the one that closes
   it, 0 for any other. An `if` opens only when it has an `else`, and the
   `with` of `{ e with .. }` closes nothing, so this takes a stack. *)
let token_roles (toks : (token * int) array) : int array =
  let roles = Array.make (Array.length toks) 0 in
  let stack = ref [] in
  (* Close the nearest [opener]; what is above it (else-less ifs) is
     dropped. No such opener: the token stays neutral. *)
  let close k opener =
    let rec go = function
      | [] -> ()
      | (t, j) :: rest when opener t ->
          roles.(j) <- 1; roles.(k) <- -1; stack := rest
      | _ :: rest -> go rest in
    go !stack in
  Array.iteri (fun k (t, _) ->
    match t with
    | LPAREN | LBRACK | LBAR | LBRACE | IF | LET | FOR | WHILE | MATCH | BEGIN ->
        stack := (t, k) :: !stack
    | RPAREN -> close k (( = ) LPAREN)
    | RBRACK -> close k (( = ) LBRACK)
    | RBAR -> close k (( = ) LBAR)
    | RBRACE -> close k (( = ) LBRACE)
    | END -> close k (( = ) BEGIN)
    | ELSE -> close k (( = ) IF)
    | IN -> close k (( = ) LET)
    | DONE -> close k (fun t -> t = FOR || t = WHILE)
    | WITH ->
        (match List.find_opt (fun (t, _) -> t = MATCH || t = LBRACE) !stack with
         | Some (MATCH, _) -> close k (( = ) MATCH)
         | _ -> ())
    | _ -> ()) toks;
  roles

(* First token index >= [k] at nesting depth 0 satisfying [p]; stops
   (None) when the enclosing construct closes first. *)
let scan cx k (p : token -> bool) : int option =
  let n = Array.length cx.toks in
  let rec go k depth =
    if k >= n then None
    else
      let t = fst cx.toks.(k) in
      if depth = 0 && p t then Some k
      else if t = EOF then None
      else if cx.roles.(k) > 0 then go (k + 1) (depth + 1)
      else if cx.roles.(k) < 0 then
        (if depth = 0 then None else go (k + 1) (depth - 1))
      else go (k + 1) depth
  in
  go k 0

(* Index of the token after the first depth-0 [p] token from [k]. *)
let after cx k p = Option.map (fun j -> j + 1) (scan cx k p)
let start_of_idx cx k = Option.bind k (tok_start cx)

(* Every depth-0 [p] token index from [k] on, up to [max] of them. *)
let scan_all cx k p max =
  let rec go k acc n =
    if n >= max then List.rev acc
    else match scan cx k p with
      | Some j -> go (j + 1) (j :: acc) (n + 1)
      | None -> List.rev acc
  in
  go k [] 0

(* Matching opener of the closer at [k], scanning backward. *)
let back_match cx k =
  let rec go k depth =
    if k < 0 then None
    else
      match tok cx k with
      | Some (RPAREN | RBRACK | RBAR | RBRACE | END) -> go (k - 1) (depth + 1)
      | Some (LPAREN | LBRACK | LBAR | LBRACE | BEGIN) ->
          if depth = 1 then Some k else go (k - 1) (depth - 1)
      | Some _ -> go (k - 1) depth
      | None -> None
  in
  go k 0

(* The token at [k] does not touch the one before it. *)
let blank_at_end cx k =
  match tok_start cx k with
  | Some s when s > 0 && s <= String.length cx.src ->
      (match cx.src.[s - 1] with
       | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' -> false
       | _ -> true)
  | _ -> true

(* A blank line separates [p] from the previous non-blank character. *)
let blank_before cx p =
  if p > String.length cx.src then false
  else
    let rec back i nl =
      if i < 0 then false
      else
        match cx.src.[i] with
        | '\n' -> back (i - 1) (nl + 1)
        | ' ' | '\t' | '\r' -> back (i - 1) nl
        | _ -> nl >= 2
    in
    back (p - 1) 0

let pop cx (limit : int) : comment list =
  let rec split acc = function
    | c :: rest when c.c_start < limit -> split (c :: acc) rest
    | rest -> (List.rev acc, rest)
  in
  let taken, rest = split [] cx.pending in
  cx.pending <- rest;
  taken

exception Format_error of string

(* Comments (and blank lines, when [blank]) before an item starting at
   [start], in place of the separator [sep]. *)
let brk cx ?(blank = false) (sep : doc) (start : int option) : doc =
  match start with
  | None -> sep
  | Some s ->
      let cs = pop cx s in
      if List.exists (fun c -> c.directive) cs then
        raise (Format_error "include directive inside a definition");
      let blank_at p = if blank && blank_before cx p then Hard else Empty in
      (match cs with
       | [] -> if blank && blank_before cx s then Hard ^^ Hard else sep
       | first :: _ ->
           let trail, owns =
             if first.trailing then (text (" " ^ first.c_text), List.tl cs)
             else (Empty, cs)
           in
           let own_docs =
             List.map (fun c -> blank_at c.c_start ^^ text c.c_text ^^ Hard) owns
           in
           trail ^^ Hard ^^ concat own_docs ^^ blank_at s)

(* ------------------------------------------------------------------ *)
(* Literals, types, patterns.                                          *)

let float_repr (f : float) : string =
  (* shortest fixed-point decimal that reads back exactly; the lexer has
     no exponent syntax *)
  let rec try_p p =
    let s = Printf.sprintf "%.*f" p f in
    if float_of_string s = f || p >= 1100 then s else try_p (p + 1)
  in
  let s = try_p 1 in
  (* strip trailing zeros, keep one digit after the point *)
  let n = String.length s in
  let rec cut k = if k > 0 && s.[k - 1] = '0' && s.[k - 2] <> '.' then cut (k - 1) else k in
  String.sub s 0 (cut n)

let float_lit f =
  if Float.sign_bit f then "-" ^ float_repr (Float.neg f) else float_repr f

let num_lit f =
  if Float.is_integer f && Float.abs f < 1e15 then
    string_of_int (int_of_float f)
  else float_lit f

let string_lit s =
  let b = Buffer.create (String.length s + 2) in
  Buffer.add_char b '"';
  String.iter
    (function
      | '"' -> Buffer.add_string b "\\\""
      | '\\' -> Buffer.add_string b "\\\\"
      | '\n' -> Buffer.add_string b "\\n"
      | '\r' -> Buffer.add_string b "\\r"
      | '\t' -> Buffer.add_string b "\\t"
      | '\b' -> Buffer.add_string b "\\b"
      | '\012' -> Buffer.add_string b "\\f"
      | c when c < ' ' || c = '\127' ->
          Buffer.add_string b (Printf.sprintf "\\%03d" (Char.code c))
      | c -> Buffer.add_char b c)
    s;
  Buffer.add_char b '"';
  Buffer.contents b

let char_lit c =
  let s =
    if c = 39 then "\\'"
    else if c = 34 then "\""
    else if c < 128 then
      let s = string_lit (String.make 1 (Char.chr c)) in
      if s = "\"\\f\"" then "\\012" else String.sub s 1 (String.length s - 2)
    else if c < 160 then Printf.sprintf "\\%03d" c
    else begin
      let b = Buffer.create 2 in
      Buffer.add_utf_8_uchar b (Uchar.of_int c);
      Buffer.contents b
    end in
  "'" ^ s ^ "'"

let rec typ_s (t : typ) : string =
  match t with
  | TVar { contents = Some t } -> typ_s t
  | TFun ([], r) -> typ_s (TFun ([ TUnit ], r))
  (* `a -> b -> c` takes two arguments; a returned function needs parens. *)
  | TFun (ps, r) ->
      let side = function
        | TTuple _ as t -> typ_s t
        | t -> typ_atom_s t in
      String.concat " -> " (List.map side (ps @ [ r ]))
  | TTuple ts -> String.concat " * " (List.map typ_atom_s ts)
  | _ -> typ_atom_s t

and typ_atom_s (t : typ) : string =
  match t with
  | TVar { contents = Some t } -> typ_atom_s t
  | TVar { contents = None } -> raise (Format_error "unannotated type in type position")
  | TInt -> "int"
  | TFloat -> "float"
  | TBool -> "bool"
  | TChar -> "char"
  | TString -> "string"
  | TUnit -> "unit"
  | TSelector -> "sel"
  | TPos -> "pos"
  | TArrStatic (((TInt | TFloat) as e), n) ->
      Printf.sprintf "arr[%s, %d]" (typ_atom_s e) n
  | TMat (((TInt | TFloat) as e), m, n) ->
      Printf.sprintf "mat[%s, %s, %d]" (typ_atom_s e) (string_of_int m) n
  | TList t -> typ_atom_s t ^ " list"
  | TArray t -> typ_atom_s t ^ " array"
  | TAdt (n, []) -> n
  | TAdt (n, [ t ]) -> typ_atom_s t ^ " " ^ n
  | TAdt (n, ts) -> "(" ^ String.concat ", " (List.map typ_s ts) ^ ") " ^ n
  | TRef t -> typ_atom_s t ^ " ref"
  | TParam v -> "'" ^ v
  | TFun _ | TTuple _ -> "(" ^ typ_s t ^ ")"
  | TArrStatic _ | TMat _ ->
      raise (Format_error "type has no surface syntax")

let param_s (x, t) =
  match t with
  | TVar { contents = None } -> x
  | t -> "(" ^ x ^ " : " ^ typ_s t ^ ")"

(* `as` binds loosest, then `|`, then `::`. *)
let rec pat_s (p : pattern) : string =
  match p with
  | PAs (p, x) -> pat_s p ^ " as " ^ x
  | POr ps -> String.concat " | " (List.map pat_cons_s ps)
  | _ -> pat_cons_s p

and pat_cons_s (p : pattern) : string =
  match p with
  | PCons (a, b) -> pat_app_s a ^ " :: " ^ pat_cons_s b
  | _ -> pat_app_s p

(* Several fields only come from an AST that desugar.ml has rewritten. *)
and pat_app_s (p : pattern) : string =
  match p with
  | PCtor (n, _) when n = list_ctor -> pat_atom_s p
  | PCtor (n, [ PInt i ]) when i < 0 -> Printf.sprintf "%s (%d)" n i
  | PCtor (n, [ p ]) -> n ^ " " ^ pat_atom_s p
  | PCtor (n, (_ :: _ as ps)) -> n ^ " " ^ pat_atom_s (PTuple ps)
  | _ -> pat_atom_s p

and pat_atom_s (p : pattern) : string =
  match p with
  | PWild -> "_"
  | PVar x -> x
  | PInt i -> string_of_int i
  | PChar c -> char_lit c
  | PStr s -> string_lit s
  | PCtor (n, []) -> n
  | PCtor (n, ps) when n = list_ctor ->
      "[" ^ String.concat "; " (List.map pat_s ps) ^ "]"
  | PCtor _ -> "(" ^ pat_s p ^ ")"
  | PNil -> "[]"
  | PCons _ | POr _ | PAs _ -> "(" ^ pat_s p ^ ")"
  | PAnnot (PWild, TUnit) -> "()"
  | PAnnot (p, t) -> "(" ^ pat_s p ^ " : " ^ typ_s t ^ ")"
  | PTuple ps ->
      (* `a, b as x` names the tuple, not b *)
      let elem = function PAs _ as p -> pat_atom_s p | p -> pat_s p in
      "(" ^ String.concat ", " (List.map elem ps) ^ ")"
  | PRecord fs ->
      (* The parser gives both names of the short `{ x }` one string. *)
      let field = function
        | ("_", PWild) -> "_"
        | (f, PVar x) when x == f -> f
        | (f, p) -> f ^ " = " ^ pat_s p in
      "{ " ^ String.concat "; " (List.map field fs) ^ " }"

(* What stands between `let` and `=`: parser.mly's [let_binding]. *)
let let_pat_s (p : pattern) : string =
  match p with
  | PCtor (n, _) when n = list_ctor -> pat_s p
  | PCtor (_, [ PCtor (n, _) ]) when n = list_ctor -> "(" ^ pat_s p ^ ")"
  | PCtor (_, [ (PInt _ | PChar _ | PStr _ | PNil) ]) | PAs ((PVar _ | PWild | PCtor (_, [])), _) ->
      "(" ^ pat_s p ^ ")"
  | PCtor _ -> pat_app_s p
  | PAs (p, x) -> pat_atom_s p ^ " as " ^ x
  | p -> pat_atom_s p

(* `let x : t = e` holds its annotation without a location. *)
let let_annot (e : expr) : string * expr =
  match e with
  | Annot (e, t) -> (" : " ^ typ_s t, e)
  | e -> ("", e)

(* ------------------------------------------------------------------ *)
(* Expressions.                                                        *)

(* What may follow an expression, for the open constructs (let, if,
   match, fun) whose last sub-expression extends as far as it can. *)
type follow =
  | FEnd    (* a closing delimiter: ) ] |] } , in then with to do done EOF *)
  | FSemi   (* ; *)
  | FBar    (* | of an enclosing match *)
  | FElse   (* else *)
  | FOp     (* an operator or postfix *)

type ctx = { lvl : int; fol : follow; stmt : bool; start : int option }

(* Precedence levels, loosest first (parser.mly's %left/%right). *)
let p_seq = 0
let p_open = 1
let p_coleq = 2
let p_pipe = 5        (* also the comparisons *)
let p_append = 6
let p_cons = 7
let p_mul = 9
let p_shift = 10
let p_prefix = 11
let p_app = 12        (* f x y *)
let p_simple = 13     (* what can be an argument *)
let p_postfix = 14    (* a.f, a.(i) *)
let p_deref = 15      (* !r: `!r.x` is `(!r).x` *)
let p_atom = 16

let binop_info = function
  | Or -> (3, "||") | And -> (4, "&&")
  | Eq -> (5, "=") | Neq -> (5, "!=") | Lt -> (5, "<") | Leq -> (5, "<=")
  | Gt -> (5, ">") | Geq -> (5, ">=")
  | Add -> (8, "+") | Sub -> (8, "-") | FAdd -> (8, "+.") | FSub -> (8, "-.")
  | Mult -> (p_mul, "*") | Div -> (p_mul, "/") | Mod -> (p_mul, "%")
  | FMult -> (p_mul, "*.") | FDiv -> (p_mul, "/.")

(* level, right-associative, spelling *)
let bitop_info = function
  | Land -> (p_mul, false, "land") | Lor -> (p_mul, false, "lor")
  | Lxor -> (p_mul, false, "lxor")
  | Lsl -> (p_shift, true, "lsl") | Lsr -> (p_shift, true, "lsr")
  | Asr -> (p_shift, true, "asr")

(* The spelling in the source, where an operator has two. *)
let op_spelling op tok =
  match op, tok with
  | Neq, Some LTGT -> "<>"
  | Mod, Some MOD -> "mod"
  | _ -> snd (binop_info op)

(* Peel locations; return the outermost anchor offset. *)
let view cx (e : expr) : int option * expr =
  match e with
  | Loc (l, _) -> (offset_of_loc cx l, strip_loc e)
  | e -> (None, e)

let anchor_tok cx a = Option.bind a (fun off -> Option.bind (tok_index cx off) (tok cx))
let anchor_idx cx a = Option.bind a (tok_index cx)

(* Surface forms the AST erases, recovered from the anchor token. *)
type unary = UNone | UNeg | UFNeg

let unary_kind cx a e =
  match e with
  | BinOp (Sub, Int 0, (Int _ | Float _)) -> UNone   (* would fold *)
  | BinOp (Sub, Int 0, _) -> (
      match anchor_idx cx a with
      | Some k when tok cx k = Some MINUS && tok cx (k - 1) <> Some (INT 0) -> UNeg
      | _ -> UNone)
  | BinOp (FSub, Float 0.0, _) when anchor_tok cx a = Some TILDE -> UFNeg
  | _ -> UNone

let is_let_destructure cx a e =
  match e with
  | Match (_, [ (_, _) ]) -> anchor_tok cx a = Some LET
  | _ -> false

(* An unwrapped Cons chain ending in Nil (a `[a; b]` literal's tail). *)
let rec list_tail_elems = function
  | Nil -> Some []
  | Cons (h, t) -> Option.map (fun l -> h :: l) (list_tail_elems t)
  | _ -> None

let list_literal e =
  match e with
  | Cons (h, t) -> Option.map (fun l -> h :: l) (list_tail_elems t)
  | _ -> None

let prec cx (e : expr) : int =
  let a, e = view cx e in
  match e with
  | Seq _ -> p_seq
  | Let _ | LetFun _ | LetAnd _ | If _ | Match _ | Lambda _
  | Sugar (IfThen _ | Function _) -> p_open
  | Sugar (Append _ | AppRight _ | Concat _) -> p_append
  | Sugar (Bit (op, _, _)) -> let (p, _, _) = bitop_info op in p
  | Sugar (Lnot _ | Assert _) | Ref _ -> p_app
  | RefSet _ | IndexSet1 _ | FieldSet _ -> p_coleq
  | BinOp (op, _, _) ->
      (match unary_kind cx a e with
       | UNeg -> p_prefix | UFNeg -> p_deref | UNone -> fst (binop_info op))
  | Cons _ -> if list_literal e <> None then p_atom else p_cons
  | Sugar (Pipe _) -> p_pipe
  | App ("String.get", [ _; _ ]) -> p_postfix      (* s.[i] *)
  | Apply _ | App _ -> p_app
  | Deref _ -> p_deref
  (* Not arguments, and nothing can follow them directly. *)
  | Selector _ | Coord _ | Command _ | For _
  | Region _ | Sugar (While _ | Downto _) -> p_prefix
  | Index1 _ | Field _ -> p_postfix
  | Int i when i < 0 -> p_prefix
  | Float f when Float.sign_bit f -> p_prefix
  | _ -> p_atom

let bare_ok cx (e : expr) (f : follow) : bool =
  match strip_loc e with
  | Let _ | LetFun _ | LetAnd _ -> (match f with FEnd | FBar | FElse -> true | _ -> false)
  | If _ | Sugar (IfThen _) -> (match f with FEnd | FSemi | FBar -> true | _ -> false)
  | Match _ when is_let_destructure cx (fst (view cx e)) (strip_loc e) ->
      (match f with FEnd | FBar | FElse -> true | _ -> false)
  | Match _ | Sugar (Function _) -> f = FEnd
  | Lambda _ -> (match f with FEnd | FBar | FElse -> true | _ -> false)
  | _ -> true

let needs_parens cx (c : ctx) (e : expr) : bool =
  prec cx e < c.lvl || not (bare_ok cx e c.fol)

let is_atom_simple e =
  match strip_loc e with
  | Int _ | Float _ | Bool _ | Char _ | Var _ | Unit | Nil | Selector _ | Str _ -> true
  | _ -> false

(* Start offset of an expression, when determinable. *)
let rec start_of cx (e : expr) : int option =
  let a, ie = view cx e in
  match ie with
  | Seq (x, _) -> start_of cx x
  | _ when a = None -> None
  | BinOp (_, l, _) when unary_kind cx a ie = UNone -> left_start cx a l 1
  | Cons (l, _) when list_literal ie = None -> left_start cx a l 1
  | RefSet (l, _) | Index1 (l, _) | App ("String.get", [ l; _ ])
  | Sugar (Append (l, _) | AppRight (l, _) | Concat (l, _) | Bit (_, l, _)) ->
      left_start cx a l 1
  | Field (l, _) -> left_start cx a l 2
  | Sugar (Pipe (l, _)) -> left_start cx a l 2
  | _ -> a

and left_start cx a l d =
  match start_of cx l with
  | Some s -> Some s
  | None -> (
      match anchor_idx cx a with
      | None -> a
      | Some k -> (
          let j = k - d in
          match tok cx j with
          | Some (RPAREN | RBRACK | RBAR | RBRACE | END) ->
              start_of_idx cx (back_match cx j)
          | Some (INT _ | FLOAT _) when tok cx (j - 1) = Some MINUS
                                     && (match strip_loc l with
                                         | Int i -> i < 0
                                         | Float f -> Float.sign_bit f
                                         | _ -> false) ->
              tok_start cx (j - 1)
          | Some _ -> tok_start cx j
          | None -> a))

(* Past any `(` or `begin` at offset [s]: the start of what a source paren wraps. *)
let skip_lparens cx s =
  let rec go k =
    match tok cx k with
    | Some (LPAREN | BEGIN) -> go (k + 1)
    | _ -> tok_start cx k in
  match Option.bind s (tok_index cx) with Some k -> go k | None -> s

let or_else a b = match a with Some _ -> a | None -> b

let rec flatten_seq e =
  match strip_loc e with
  | Seq (a, b) -> a :: flatten_seq b
  | _ -> [ e ]

(* A parameter that is a pattern was parsed into `__tup<i>`, taken apart
   by a match at the start of the body (parser.mly's [func]). Undo that. *)
let split_params (ps : (string * typ) list) (body : expr)
    : string list * expr =
  let typed s t = match t with
    | TVar { contents = None } -> s
    | t -> "(" ^ s ^ " : " ^ typ_s t ^ ")" in
  let rec go ps body =
    match ps with
    | [] -> ([], body)
    | (x, t) :: rest ->
        (match strip_loc body with
         | Match (v, [ (p, inner) ])
           when strip_loc v = Var x && String.starts_with ~prefix:"__tup" x ->
             let ds, b = go rest inner in
             (typed (pat_atom_s p) t :: ds, b)
         | _ ->
             let ds, b = go rest body in
             ((if x = "__unit" then "()" else param_s (x, t)) :: ds, b)) in
  let ds, body = go ps body in
  ((if ds = [] then [ "()" ] else ds), body)

let fun_header f ps ret =
  let ret_s = match ret with
    | TVar { contents = None } -> " ="
    | t -> " : " ^ typ_s t ^ " =" in
  group (text f ^^ nest 4 (concat (List.map (fun s -> line ^^ text s) ps))
         ^^ text ret_s)

(* What stands before the body of a definition, the body, and whether the
   body is the `fun` of `let f = fun ..`. *)
let fun_parts f ps ret body =
  match ps with
  | [ (p, _) ] when p = value_param ->
      let t = match ret with
        | TVar { contents = None } -> "" | t -> " : " ^ typ_s t in
      (text (f ^ t ^ " ="), body, true)
  | _ ->
      let ps, body = split_params ps body in (fun_header f ps ret, body, false)

let rec pp cx (c : ctx) (e : expr) : doc =
  if needs_parens cx c e then
    let inner = pp cx { lvl = p_seq; fol = FEnd; stmt = false; start = c.start } e in
    text "(" ^^ nest 1 inner ^^ text ")"
  else pp_bare cx c e

and sub ?(stmt = false) ?start lvl fol = { lvl; fol; stmt; start }

and pp_bare cx (c : ctx) (e : expr) : doc =
  let a, ie = view cx e in
  let akx = anchor_idx cx a in
  match ie with
  | Loc _ -> assert false
  | Int i -> text (string_of_int i)
  | Float f -> text (float_lit f)
  | Bool b -> text (if b then "true" else "false")
  | Str s -> text (string_lit s)
  | Char c -> text (char_lit c)
  | Var x -> text x
  | Selector s -> text s
  | Unit -> text "()"
  | Sugar (Operator s) -> text ("( " ^ s ^ " )")
  | Nil -> text "[]"
  | Coord (x, y, z) ->
      let part = function
        | Abs f -> num_lit f
        | Rel None -> "~" | Rel (Some f) -> "~" ^ num_lit f
        | Local None -> "^" | Local (Some f) -> "^" ^ num_lit f
      in
      text (Printf.sprintf "<%s, %s, %s>" (part x) (part y) (part z))
  | Command s -> text ("cmd! " ^ string_lit s)
  | Seq _ ->
      let items = flatten_seq ie in
      let n = List.length items in
      (* The context's start may be a `(` wrapping the whole sequence;
         scanning for `;` from there would skip the sequence. *)
      let starts = ref (or_else (start_of cx (List.hd items)) (skip_lparens cx c.start)) in
      let docs =
        List.mapi
          (fun k it ->
            let last = k = n - 1 in
            let st = or_else !starts (start_of cx it) in
            let sep =
              if k = 0 then Empty
              else brk cx ~blank:c.stmt (if c.stmt then Hard else line) st
            in
            let d =
              pp cx (sub ?start:st p_open (if last then c.fol else FSemi)) it
            in
            (* next item starts after this one's depth-0 `;` *)
            starts :=
              (match Option.bind st (tok_index cx) with
               | Some k -> start_of_idx cx (after cx k (fun t -> t = SEMICOLON))
               | None -> None);
            sep ^^ d ^^ (if last then Empty else text ";"))
          items
      in
      let d = concat docs in
      if c.stmt then d else group d
  | BinOp (op, l, r) -> (
      match unary_kind cx a ie with
      | UNeg -> text "-" ^^ pp cx (sub p_prefix c.fol) r
      | UFNeg -> text "~-. " ^^ pp cx (sub p_deref FOp) r
      | UNone ->
          let p, _ = binop_info op in
          let s = op_spelling op (anchor_tok cx a) in
          let dl = pp cx (sub ?start:c.start p FOp) l in
          let dr = pp cx (sub (p + 1) c.fol) r in
          dl ^^ text (" " ^ s) ^^ group (nest 2 (line ^^ dr)))
  | Cons (h, t) -> (
      match list_literal ie with
      | Some elems ->
          let starts = elem_starts cx akx SEMICOLON (List.length elems) in
          let body = elems_body cx elems starts SEMICOLON soft false in
          group (text "[" ^^ nest 2 body ^^ soft ^^ text "]")
      | None ->
          let dl = pp cx (sub ?start:c.start (p_cons + 1) FOp) h in
          let dr = pp cx (sub p_cons c.fol) t in
          dl ^^ text " ::" ^^ group (nest 2 (line ^^ dr)))
  | RefSet (_, r) | IndexSet1 (_, _, r) | FieldSet (_, _, r) ->
      let dl =
        match ie with
        | RefSet (l, _) -> pp cx (sub ?start:c.start (p_coleq + 1) FOp) l
        | IndexSet1 (x, i, _) -> pp cx (sub p_postfix FOp) (Index1 (x, i))
        | FieldSet (x, f, _) -> pp cx (sub p_postfix FOp) (Field (x, f))
        | _ -> assert false
      in
      (* an open construct on the right of := reads naturally bare *)
      let rl = match strip_loc r with
        | If _ | Let _ | LetFun _ | LetAnd _ | Match _ | Lambda _
        | Sugar (IfThen _ | Function _) -> p_open
        | _ -> p_coleq
      in
      let dr = pp cx (sub rl c.fol) r in
      dl ^^ text (match ie with RefSet _ -> " :=" | _ -> " <-")
      ^^ group (nest 2 (line ^^ dr))
  | Sugar (Append (l, r)) -> infix cx c p_append true "@" l r
  | Sugar (Concat (l, r)) -> infix cx c p_append true "^" l r
  | Sugar (AppRight (l, r)) ->
      infix ~right_lvl:(last_arg_lvl r p_append) cx c p_append true "@@" l r
  | Sugar (Bit (op, l, r)) ->
      let (p, right, s) = bitop_info op in
      infix cx c p right s l r
  | Sugar (Assert (_, x)) -> text "assert " ^^ pp cx (sub p_simple FOp) x
  | Annot (x, t) ->
      let st = match akx with Some k -> tok_start cx (k + 1) | None -> None in
      let dx =
        pp cx (sub ?start:(or_else st (start_of cx x)) p_seq FEnd) x in
      group (text "(" ^^ nest 1 dx ^^ nest 2 (line ^^ text (": " ^ typ_s t))
             ^^ text ")")
  | Sugar (Lnot x) -> text "lnot " ^^ pp cx (sub p_simple FOp) x
  | Sugar (IfThen _) -> pp_if cx c a ie
  | Sugar (Function arms) -> text "function" ^^ arms_doc cx c akx arms
  | Sugar (While (cond, body)) ->
      let cst = match akx with Some k -> tok_start cx (k + 1) | None -> None in
      let dc = pp cx (sub ?start:(or_else cst (start_of cx cond)) p_seq FEnd) cond in
      text "while " ^^ dc ^^ do_done cx akx body
  | Sugar (Downto (i, hi, lo, body)) ->
      let dhi = pp cx (sub p_open FEnd) hi in
      let dlo = pp cx (sub p_open FEnd) lo in
      text ("for " ^ i ^ " = ") ^^ dhi ^^ text " downto " ^^ dlo
      ^^ do_done cx akx body
  | Sugar (Update (e, fs)) ->
      let d = pp cx (sub p_simple FEnd) e in
      let w = match akx with
        | Some k -> scan cx (k + 1) (fun t -> t = WITH) | None -> None in
      group (text "{ " ^^ d ^^ text " with" ^^ fields_doc cx w fs)
  | LetFun _ | LetAnd _ ->
      let recursive, bs, body = match ie with
        | LetFun (r, fs, body) -> (r, List.map (fun f -> BFun f) fs, body)
        | LetAnd (bs, body) -> (false, bs, body)
        | _ -> assert false in
      let first = match akx with
        | Some k -> Some (if recursive then k + 1 else k) | None -> None in
      let docs, _ =
        List.fold_left (fun (docs, k) b ->
          let header, b, value = match b with
            | BFun (f, ps, ret, b) -> fun_parts f ps ret b
            | BPat (p, e) ->
                let t, e = let_annot e in
                (text (let_pat_s p ^ t ^ " ="), e, false) in
          (* k: the token before the function's name *)
          let st = match k with
            | Some k -> after cx (k + 1) (fun t -> t = EQUAL) | None -> None in
          let next = match st with
            | Some j -> scan cx j (fun t -> t = ANDKW) | None -> None in
          let bst = or_else (start_of_idx cx st) (start_of cx b) in
          let lead =
            if docs <> [] then brk cx Hard (start_of_idx cx k) ^^ text "and "
            else text (if recursive then "let rec " else "let ") in
          let sep = brk cx line bst in
          let db = pp cx (sub ~stmt:true ?start:bst p_seq FEnd) b in
          let last = List.length docs = List.length bs - 1 in
          let d =
            lead ^^
            group (header ^^ fun_body value b sep db
                   ^^ if last then line ^^ text "in" else Empty) in
          (d :: docs, next)) ([], first) bs in
      let_rest cx c akx (concat (List.rev docs)) body
  | When _ -> raise (Format_error "`when` outside a match arm")
  | Ref x -> text "ref " ^^ pp cx (sub p_simple FOp) x
  | Deref x -> text "!" ^^ pp cx (sub p_deref FOp) x
  | Index1 (x, i) ->
      let dx = postfix_left cx c x in
      let di = pp cx (sub p_open FEnd) i in
      dx ^^ text ".(" ^^ di ^^ text ")"
  | App ("String.get", [ x; i ]) ->
      let dx = postfix_left cx c x in
      let di = pp cx (sub p_open FEnd) i in
      dx ^^ text ".[" ^^ di ^^ text "]"
  | Field (x, f) ->
      let dx = postfix_left cx c x in
      dx ^^ text ("." ^ f)
  | App (f, args) ->
      juxtaposed cx c (Var f) (if args = [] then [ Unit ] else args)
  | Sugar (Pipe (l, r)) ->
      let dl = pp cx (sub ?start:c.start p_pipe FOp) l in
      let dr = pp cx (sub (last_arg_lvl r (p_pipe + 1)) c.fol) r in
      dl ^^ group (nest 2 (line ^^ text "|> " ^^ dr))
  | Apply (f, args) -> juxtaposed cx c f args
  | Tuple es ->
      let starts = elem_starts cx akx COMMA (List.length es) in
      args_doc (elems_body cx es starts COMMA soft false)
  | Record fs ->
      group (text "{" ^^ fields_doc cx akx fs)
  | Array [] -> text "[||]"
  | Array es ->
      let starts = elem_starts cx akx SEMICOLON (List.length es) in
      let body = elems_body cx es starts SEMICOLON line (List.for_all is_atom_simple es) in
      group (text "[|" ^^ nest 2 body ^^ line ^^ text "|]")
  | For (i, lo, hi, body) ->
      let dlo = pp cx (sub p_open FEnd) lo in
      let dhi = pp cx (sub p_open FEnd) hi in
      text ("for " ^ i ^ " = ") ^^ dlo ^^ text " to " ^^ dhi
      ^^ do_done cx akx body
  | Region (_, body) ->
      let bst = match akx with
        | Some k when tok cx (k + 5) = Some ARROW -> tok_start cx (k + 6)
        | _ -> None in
      let bst = or_else bst (start_of cx body) in
      let sep = brk cx line bst in
      let db = pp cx (sub ~stmt:true ?start:bst p_seq FEnd) body in
      group (text "region (fun () ->" ^^ nest 2 (sep ^^ db) ^^ text ")")
  | Lambda (ps, body) ->
      let ps, body = split_params ps body in
      let bst = match akx with
        | Some k -> start_of_idx cx (after cx (k + 1) (fun t -> t = ARROW))
        | None -> None in
      let bst = or_else bst (start_of cx body) in
      let sep = brk cx line bst in
      let db = pp cx (sub ?start:bst p_seq c.fol) body in
      group
        (text ("fun " ^ String.concat " " ps ^ " ->")
         ^^ nest 2 (sep ^^ db))
  | Let (x, rhs, body) ->
      let t, rhs = let_annot rhs in
      let rst = match akx with
        | Some k -> start_of_idx cx (after cx (k + 1) (fun t -> t = EQUAL))
        | None -> None in
      let rst = or_else rst (start_of cx rhs) in
      let head = let_head cx ("let " ^ x ^ t ^ " =") rst rhs in
      let_rest cx c akx head body
  | Match (scrut, [ (p, body) ]) when is_let_destructure cx a ie ->
      let t, scrut = let_annot scrut in
      let rst = match akx with
        | Some k -> start_of_idx cx (after cx (k + 1) (fun t -> t = EQUAL))
        | None -> None in
      let rst = or_else rst (start_of cx scrut) in
      let head = let_head cx ("let " ^ let_pat_s p ^ t ^ " =") rst scrut in
      let_rest cx c akx head body
  | Match (scrut, arms) ->
      let sst = match akx with Some k -> tok_start cx (k + 1) | None -> None in
      let ds = pp cx (sub ?start:(or_else sst (start_of cx scrut)) p_seq FEnd) scrut in
      let w = match akx with
        | Some k -> scan cx (k + 1) (fun t -> t = WITH) | None -> None in
      text "match " ^^ ds ^^ text " with" ^^ arms_doc cx c w arms
  | If _ -> pp_if cx c a ie
  | Closure _ -> raise (Format_error "closure node has no surface syntax")

(* The body [db] of a function after its header. A `fun` or `function`
   that is the whole value starts on the header's line. *)
and fun_body value b sep db =
  if value && not (hard_of sep) then
    match strip_loc b with
    | Sugar _ -> nest 2 (text " " ^^ db)
    | _ -> text " " ^^ db
  else nest 2 (sep ^^ db)

and juxtaposed cx c f args =
  let head = pp cx (sub ?start:c.start p_simple FOp) f in
  let arg e = line ^^ pp cx (sub p_simple FOp) e in
  group (head ^^ nest 2 (concat (List.map arg args)))

(* The level to print the right operand of `@@` or `|>` at: a function
   there needs no parentheses. *)
and last_arg_lvl r lvl =
  match strip_loc r with
  | Lambda _ | Sugar (Function _) -> p_open
  | _ -> lvl

(* [l s r] at level [p]. *)
and infix ?right_lvl cx c p right s l r =
  let dl = pp cx (sub ?start:c.start (if right then p + 1 else p) FOp) l in
  let lvl = Option.value right_lvl ~default:(if right then p else p + 1) in
  let dr = pp cx (sub lvl c.fol) r in
  dl ^^ text (" " ^ s) ^^ group (nest 2 (line ^^ dr))

(* `do body done` of the loop whose keyword is token [akx]. *)
and do_done cx akx body =
  let bst = match akx with
    | Some k -> start_of_idx cx (after cx (k + 1) (fun t -> t = DO))
    | None -> None in
  let bst = or_else bst (start_of cx body) in
  let sep = brk cx Hard bst in
  let db = pp cx (sub ~stmt:true ?start:bst p_seq FEnd) body in
  text " do" ^^ nest 2 (sep ^^ db) ^^ Hard ^^ text "done"

(* ` f = e; .. }`, the fields starting after token [open_k]. *)
and fields_doc cx open_k fs =
  let starts = elem_starts cx open_k SEMICOLON (List.length fs) in
  let ds =
    List.mapi
      (fun k ((f, v), st) ->
        let last = k = List.length fs - 1 in
        let b = brk cx line st in
        let semi = if last then Empty else text ";" in
        match v with
        | Var x when x == f -> b ^^ text f ^^ semi
        | _ ->
        let dv = pp cx (sub p_open (if last then FEnd else FSemi)) v in
        b ^^ text (f ^ " = ") ^^ dv ^^ semi)
      (List.combine fs starts)
  in
  nest 2 (concat ds) ^^ line ^^ text "}"

(* Match arms; [w] is the `with` or `function` token before them. *)
and arms_doc cx c w arms =
    let arm_starts =
      match w with
      | None -> List.map (fun _ -> None) arms
      | Some w ->
          let first = w + 1 in
          let from = if tok cx first = Some BAR then first + 1 else first in
          (* past an arm's arrow, so an or-pattern's `|` is no arm *)
          let rec bars from n =
            if n = 0 then []
            else
              match Option.bind (after cx from (fun t -> t = ARROW))
                      (fun j -> scan cx j (fun t -> t = BAR)) with
              | Some j -> j :: bars (j + 1) (n - 1)
              | None -> [] in
          let idxs = first :: bars from (List.length arms - 1) in
          List.mapi (fun k _ -> if k < List.length idxs then Some (List.nth idxs k) else None) arms
    in
    let n = List.length arms in
    let darms =
      List.mapi
        (fun k ((p, body), ai) ->
          let last = k = n - 1 in
          let ast = Option.bind ai (tok_start cx) in
          let sep = brk cx Hard ast in
          let head, body =
            match body with
            | When (g, b) ->
                let dg = pp cx (sub p_pipe FEnd) g in
                (text ("| " ^ pat_s p ^ " when ") ^^ dg ^^ text " ->", b)
            | b -> (text ("| " ^ pat_s p ^ " ->"), b) in
          let bst = match ai with
            | Some i -> start_of_idx cx (after cx i (fun t -> t = ARROW))
            | None -> None in
          let bst = or_else bst (start_of cx body) in
          let bsep = brk cx line bst in
          let db = pp cx (sub ?start:bst p_seq (if last then c.fol else FBar)) body in
          sep ^^ group (head ^^ nest 4 (bsep ^^ db)))
        (List.combine arms arm_starts)
    in
    concat darms

and postfix_left cx c x =
  (* `1.(0)` would lex as the float `1.`. *)
  let rec literal_end e =
    match strip_loc e with
    | Int _ | Float _ | Bool _ -> true
    | Deref e | BinOp (FSub, Float 0.0, e) -> literal_end e
    | _ -> false in
  let needs = literal_end x || prec cx x < p_postfix in
  let st = c.start in
  if needs then text "(" ^^ nest 1 (pp cx (sub ?start:st p_seq FEnd) x) ^^ text ")"
  else pp cx (sub ?start:st p_postfix FOp) x

and args_doc body = group (text "(" ^^ nest 2 body ^^ soft ^^ text ")")

(* Element start offsets for a bracketed list whose opener is token
   [open_k]: the token after the opener, then after each depth-0 sep. *)
and elem_starts cx open_k sep n =
  match open_k with
  | None -> List.init n (fun _ -> None)
  | Some k ->
      let seps = scan_all cx (k + 1) (fun t -> t = sep) (n - 1) in
      let idxs = (k + 1) :: List.map (fun j -> j + 1) seps in
      List.init n (fun i -> if i < List.length idxs then tok_start cx (List.nth idxs i) else None)

(* Separated elements, each preceded by its break point ([first] before
   the first one, a space/newline after each separator); laid out with
   [fill] when [use_fill] and no comment forced a break. *)
and elems_body cx es starts sep first use_fill =
  let n = List.length es in
  let sep_s = if sep = SEMICOLON then ";" else "," in
  let items =
    List.mapi
      (fun k (e, st) ->
        let st = or_else st (start_of cx e) in
        let b = brk cx (if k = 0 then first else line) st in
        let fol = if sep = SEMICOLON && k < n - 1 then FSemi else FEnd in
        let d = pp cx (sub ?start:st p_open fol) e in
        (b, if k < n - 1 then d ^^ text sep_s else d))
      (List.combine es starts)
  in
  if use_fill && not (List.exists (fun (b, _) -> hard_of b) items) then
    first ^^ fill (List.map snd items)
  else concat (List.map (fun (b, d) -> b ^^ d) items)

and let_head cx kw rst rhs =
  let hug = match strip_loc rhs with
    | Array _ | Record _ -> true
    | Cons _ as l -> list_literal l <> None
    | _ -> false
  in
  let sep = brk cx line rst in
  let dr = pp cx (sub ?start:rst p_seq FEnd) rhs in
  if hug && not (hard_of sep) then text (kw ^ " ") ^^ dr ^^ text " in"
  else group (text kw ^^ nest 2 (sep ^^ dr) ^^ line ^^ text "in")

and let_rest cx c akx head body =
  let bst = match akx with
    | Some k -> start_of_idx cx (after cx (k + 1) (fun t -> t = IN))
    | None -> None in
  let bst = or_else bst (start_of cx body) in
  let sep = brk cx ~blank:true Hard bst in
  let db = pp cx (sub ~stmt:true ?start:bst p_seq c.fol) body in
  head ^^ sep ^^ db

and pp_if cx c a ie =
  (* flatten the else-if chain *)
  let rec chain a e acc =
    match e with
    | Sugar (IfThen (cond, th)) ->
        let tst = match anchor_idx cx a with
          | Some k -> start_of_idx cx (after cx (k + 1) (fun t -> t = THEN))
          | None -> None in
        (List.rev ((cond, th, tst, None) :: acc), None)
    | If (cond, th, el) -> (
        let akx = anchor_idx cx a in
        let tst = match akx with
          | Some k -> start_of_idx cx (after cx (k + 1) (fun t -> t = THEN))
          | None -> None in
        let ekw = match Option.bind tst (fun s -> tok_index cx s) with
          | Some k -> scan cx k (fun t -> t = ELSE)
          | None -> None in
        let est = start_of_idx cx (Option.map (fun j -> j + 1) ekw) in
        let ekw = start_of_idx cx ekw in
        let acc = (cond, th, tst, ekw) :: acc in
        let a', el' = view cx el in
        match el' with
        | If _ | Sugar (IfThen _) -> chain a' el' acc
        | _ -> (List.rev acc, Some (el, est)))
    | _ -> assert false
  in
  let conds, last_else = chain a ie [] in
  let n = List.length conds in
  let branch ~fol st e =
    let block = needs_parens cx (sub p_open fol) e in
    let st = or_else st (start_of cx e) in
    if block then
      (* comments just inside a source `(` belong at the block head *)
      let st = skip_lparens cx st in
      let sep = brk cx line st in
      let d = pp cx (sub ?start:st p_seq FEnd) e in
      (true, text " (" ^^ nest 2 ((if hard_of sep then sep else soft) ^^ d) ^^ soft ^^ text ")")
    else
      let sep = brk cx line st in
      let d = pp cx (sub ?start:st p_open fol) e in
      (false, group (nest 2 (sep ^^ d)))
  in
  let parts =
    List.mapi
      (fun k (cond, th, tst, ekw) ->
        let dc = pp cx (sub p_open FEnd) cond in
        let final = k = n - 1 && last_else = None in
        let blk, dth = branch ~fol:(if final then c.fol else FElse) tst th in
        let kw = if k = 0 then text "if " else text "else if " in
        (* comments before `else` stay with the branch they follow *)
        let sep =
          if final then Empty
          else brk cx (if blk then text " " else line) ekw in
        (kw ^^ dc ^^ text " then" ^^ dth, sep))
      conds
  in
  let del = match last_else with
    | Some (el, est) -> text "else" ^^ snd (branch ~fol:c.fol est el)
    | None -> Empty in
  let rec assemble = function
    | [] -> del
    | (d, sep) :: rest -> d ^^ sep ^^ assemble rest
  in
  group (assemble parts)

(* ------------------------------------------------------------------ *)
(* Definitions.                                                        *)

let tyvars_s = function
  | [] -> ""
  | [ p ] -> "'" ^ p ^ " "
  | ps -> "(" ^ String.concat ", " (List.map (fun p -> "'" ^ p) ps) ^ ") "

(* [kw]: `type`, or `and` inside a group. *)
let rec def_doc ?(pub = false) ?(kw = "type") cx (d : def) (k : int option) : doc =
  match d with
  | Val _ | Do _ ->
      let x, e = match d with
        | Val (x, e) -> (x, e)
        | Do (p, e) -> (let_pat_s p, e)
        | _ -> assert false in
      let t, e = let_annot e in
      let x = x ^ t in
      let kw = if Option.bind k (tok cx) = Some ANDKW then "and " else "let " in
      let st = match k with
        | Some k -> start_of_idx cx (after cx (k + 1) (fun t -> t = EQUAL))
        | None -> None in
      let st = or_else st (start_of cx e) in
      let hug = match strip_loc e with
        | Array _ | Record _ -> true
        | Cons _ as l -> list_literal l <> None
        | _ -> false
      in
      let sep = brk cx line st in
      let de = pp cx (sub ~stmt:true ?start:st p_seq FEnd) e in
      if hug && not (hard_of sep) then text (kw ^ x ^ " = ") ^^ de
      else group (text (kw ^ x ^ " =") ^^ nest 2 (sep ^^ de))
  | Fun (f, ps, ret, body) ->
      let st = match k with
        | Some k -> start_of_idx cx (after cx (k + 1) (fun t -> t = EQUAL))
        | None -> None in
      let st = or_else st (start_of cx body) in
      let kw = match k, Option.bind k (tok cx) with
        | Some k, Some LET when tok cx (k + 1) = Some REC -> "let rec "
        | _, Some ANDKW -> "and "
        | Some _, _ -> "let "
        | None, _ ->
            let rec mentions e =
              e = Var f || List.exists mentions (sub_exprs e) in
            if mentions body then "let rec " else "let " in
      let header, body, value = fun_parts f ps ret body in
      let header = text ((if pub then "pub " else "") ^ kw) ^^ header in
      let sep = brk cx line st in
      let db = pp cx (sub ~stmt:true ?start:st p_seq FEnd) body in
      group (header ^^ fun_body value body sep db)
  | TypeAlias (n, params, t) ->
      let st = match k with
        | Some k -> start_of_idx cx (after cx (k + 1) (fun t -> t = EQUAL))
        | None -> None in
      let sep = brk cx line st in
      group (text (kw ^ " " ^ tyvars_s params ^ n ^ " =")
             ^^ nest 2 (sep ^^ text (typ_s t)))
  | TypeRec ds ->
      let docs, _ =
        List.fold_left (fun (acc, k) d ->
          let first = acc = Empty in
          let next = match k with
            | Some k -> scan cx (k + 1) (fun t -> t = ANDKW) | None -> None in
          let sep =
            if first then Empty
            else brk cx ~blank:true Hard (start_of_idx cx k) in
          let dd = def_doc ~kw:(if first then kw else "and") cx d k in
          (acc ^^ sep ^^ dd, next)) (Empty, k) ds in
      docs
  | TypeDecl (n, params, ctors) ->
      let ps = tyvars_s params in
      let starts =
        match k with
        | Some k -> (
            match scan cx (k + 1) (fun t -> t = EQUAL) with
            | Some e ->
                let first = e + 1 in
                let from = if tok cx first = Some BAR then first + 1 else first in
                let bars = scan_all cx from (fun t -> t = BAR) (List.length ctors - 1) in
                List.map (fun i -> tok_start cx i) (first :: bars)
            | None -> [])
        | None -> []
      in
      let ctor_s (c, ts) =
        match ts with
        | [] -> c
        | ts -> c ^ " of " ^ String.concat " * " (List.map typ_atom_s ts)
      in
      let ds =
        List.mapi
          (fun i c ->
            let st = if i < List.length starts then List.nth starts i else None in
            let sep = brk cx line st in
            sep ^^ IfBreak ("| ", (if i = 0 then "" else "| ")) ^^ text (ctor_s c))
          ctors
      in
      group (text (kw ^ " " ^ ps ^ n ^ " =") ^^ nest 2 (concat ds))
  | RecordDecl (n, params, fs) ->
      let starts =
        match k with
        | Some k -> (
            match scan cx (k + 1) (fun t -> t = LBRACE) with
            | Some b -> elem_starts cx (Some b) SEMICOLON (List.length fs)
            | None -> List.map (fun _ -> None) fs)
        | None -> List.map (fun _ -> None) fs
      in
      let nf = List.length fs in
      let ds =
        List.mapi
          (fun i ((f, t), st) ->
            let sep = brk cx line st in
            let m =
              if List.mem (n, f) !mutable_fields then "mutable " else "" in
            sep ^^ text (m ^ f ^ " : " ^ typ_s t ^ if i < nf - 1 then ";" else ""))
          (List.combine fs starts)
      in
      group (text (kw ^ " " ^ tyvars_s params ^ n ^ " = {") ^^ nest 2 (concat ds) ^^ line ^^ text "}")

(* ------------------------------------------------------------------ *)
(* Driver.                                                             *)

type parsed = {
  program : program;
  cx : cx;
  def_starts : int list;   (* token index of each definition's keyword *)
  pubs : string list;      (* `pub let` names (4a), source order *)
}

let parse_source (text : string) : parsed =
  (* blank include directives, keeping offsets *)
  let lines = String.split_on_char '\n' text in
  let directives = ref [] in
  let off = ref 0 in
  let blanked =
    List.map
      (fun l ->
        let r =
          match Source_include.parse_directive l with
          | Some _ ->
              directives :=
                { c_start = !off; c_text = String.trim l; trailing = false;
                  directive = true } :: !directives;
              String.map (fun ch -> if ch = '\r' then ch else ' ') l
          | None -> l
        in
        off := !off + String.length l + 1;
        r)
      lines
  in
  let src = String.concat "\n" blanked in
  Srcloc.set_line_map [||];
  let lexbuf = Lexing.from_string src in
  let toks = ref [] in
  let lex lb =
    let t = Lexer.read lb in
    toks := (t, (Lexing.lexeme_start_p lb).Lexing.pos_cnum) :: !toks;
    t
  in
  Lexer.comments := [];
  Lexer.record_comments := true;
  Ast.pub_funs := [];
  let program =
    Fun.protect
      ~finally:(fun () -> Lexer.record_comments := false)
      (fun () ->
        try Parser.prog lex lexbuf with
        | Parser.Error | Lexer.SyntaxError _ as e ->
            let p = Lexing.lexeme_start_p lexbuf in
            failwith
              (Printf.sprintf "%d:%d: %s" p.Lexing.pos_lnum
                 (p.Lexing.pos_cnum - p.Lexing.pos_bol + 1)
                 (match e with
                  | Lexer.SyntaxError m -> "syntax error: " ^ m
                  | _ -> "parse error")))
  in
  let toks = Array.of_list (List.rev !toks) in
  let tok_at = Hashtbl.create (Array.length toks) in
  Array.iteri (fun i (_, s) -> Hashtbl.replace tok_at s i) toks;
  let line_starts = compute_line_starts src in
  let comments =
    List.rev_map
      (fun (s, _, txt) ->
        (* trailing: non-blank text before it on its line *)
        let rec back i =
          if i < 0 then false
          else match src.[i] with
            | '\n' | '\r' -> false
            | ' ' | '\t' -> back (i - 1)
            | _ -> true
        in
        { c_start = s; c_text = txt; trailing = back (s - 1); directive = false })
      !Lexer.comments
  in
  Lexer.comments := [];
  let pending =
    List.stable_sort (fun x y -> compare x.c_start y.c_start)
      (comments @ List.rev !directives)
  in
  (* blank-line detection reads the original text, where an include
     line is not blank *)
  let cx = { src = text; toks; tok_at; roles = token_roles toks; line_starts;
             pending } in
  (* definition keywords: type, and a `let` or `and` outside every other *)
  let def_starts = ref [] in
  let depth = ref 0 in
  let in_let = ref false in       (* the current definition is a `let` *)
  let start i ~is_let =
    in_let := is_let;
    if i = 0 || tok cx (i - 1) <> Some PUB then def_starts := i :: !def_starts in
  Array.iteri
    (fun i (t, _) ->
      depth := !depth + cx.roles.(i);
      match t with
      | TYPE | PUB -> start i ~is_let:false
      (* A top-level `let` is the one no `in` closes. *)
      | LET when !depth = 0 -> start i ~is_let:true
      | ANDKW when !depth = 0 && !in_let -> start i ~is_let:true
      | _ -> ())
    toks;
  let pubs = List.rev_map fst !Ast.pub_funs in
  Ast.pub_funs := [];
  { program; cx; def_starts = List.rev !def_starts; pubs }

let format_parsed ?(width = 80) (p : parsed) : string =
  let cx = p.cx in
  let starts =
    if List.length p.def_starts = List.length p.program then
      List.map (fun k -> Some k) p.def_starts
    else List.map (fun _ -> None) p.program
  in
  (* Between definitions: a newline, plus a blank line where the source
     had one (always, when positions are unknown). *)
  let gap first pos =
    if first then Empty
    else
      match pos with
      | Some q -> Hard ^^ (if blank_before cx q then Hard else Empty)
      | None -> Hard ^^ Hard
  in
  let emitted = ref false in
  let docs =
    List.map
      (fun (d, k) ->
        let s = Option.bind k (tok_start cx) in
        let cs = match s with Some s -> pop cx s | None -> [] in
        let trail, owns =
          match cs with
          | c :: rest when c.trailing && !emitted -> (text (" " ^ c.c_text), rest)
          | _ -> (Empty, cs)
        in
        let own =
          List.map
            (fun c ->
              let g = gap (not !emitted) (Some c.c_start) in
              emitted := true;
              g ^^ text c.c_text)
            owns
        in
        let g = gap (not !emitted) s in
        emitted := true;
        (* `pub let` (4a): the AST has no marker; the definition starts
           at the PUB token when positions are known, else go by name. *)
        let pub =
          match d, k with
          | Fun _, Some k -> tok cx k = Some PUB
          | Fun (f, _, _, _), None -> List.mem f p.pubs
          | _ -> false
        in
        let k = if pub then Option.map (fun k -> k + 1) k else k in
        let dd = def_doc ~pub cx d k in
        trail ^^ concat own ^^ g ^^ dd)
      (List.combine p.program starts)
  in
  let rest = pop cx max_int in
  let tail =
    List.map
      (fun c ->
        if c.trailing && !emitted then text (" " ^ c.c_text)
        else begin
          let g = gap (not !emitted) (Some c.c_start) in
          emitted := true;
          g ^^ text c.c_text
        end)
      rest
  in
  let d = concat docs ^^ concat tail in
  let out = render ~width d in
  if out = "" then "" else out ^ "\n"

let format_string ?width (text : string) : string =
  format_parsed ?width (parse_source text)

(* Pretty-print an AST with no source attached (canonical surface). *)
let program_to_string ?(width = 80) (p : program) : string =
  let cx = empty_cx () in
  let docs = List.map (fun d -> def_doc cx d None) p in
  render ~width (join (Hard ^^ Hard) docs) ^ "\n"

(* Comment texts in source order (directives excluded). *)
let comments_of (text : string) : string list =
  let p = parse_source text in
  List.filter_map (fun c -> if c.directive then None else Some c.c_text) p.cx.pending

let directives_of (text : string) : string list =
  let p = parse_source text in
  List.filter_map (fun c -> if c.directive then Some c.c_text else None) p.cx.pending

(* Check the formatter's guarantees on [text]; returns the problems. *)
let verify ?width (text : string) : string list =
  let errs = ref [] in
  let err s = errs := s :: !errs in
  (try
     let orig = parse_source text in
     let out = format_string ?width text in
     let again = parse_source out in
     let strip p = List.map strip_positions_def p in
     if strip orig.program <> strip again.program then
       err "formatted program parses to a different AST";
     if orig.pubs <> again.pubs then err "`pub` markers changed";
     let sort = List.sort compare in
     if sort (comments_of text) <> sort (comments_of out) then
       err "comment multiset changed";
     if directives_of text <> directives_of out then
       err "include directives changed";
     let out2 = format_string ?width out in
     if out2 <> out then err "not idempotent"
   with
   | Format_error m -> err ("format error: " ^ m)
   | Lexer.SyntaxError m -> err ("syntax error: " ^ m)
   | Parser.Error -> err "parse error"
   | Failure m -> err ("failure: " ^ m));
  List.rev !errs
