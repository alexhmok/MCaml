{
  open Parser
  open Lexing
  exception SyntaxError of string
  let next_line lexbuf =
    let pos = lexbuf.lex_curr_p in
    lexbuf.lex_curr_p <- { pos with pos_bol = lexbuf.lex_curr_pos; pos_lnum = pos.pos_lnum + 1 }
  (* A string literal's chunk may span newlines; keep pos_lnum/pos_bol
     in step so every later token reports its true line. *)
  let bump_lines lexbuf =
    let s = Lexing.lexeme lexbuf in
    let start = lexbuf.lex_start_p.pos_cnum in
    String.iteri (fun k c ->
      if c = '\n' then
        let pos = lexbuf.lex_curr_p in
        lexbuf.lex_curr_p <-
          { pos with pos_lnum = pos.pos_lnum + 1; pos_bol = start + k + 1 })
      s

  let add_char_code buf n = Buffer.add_utf_8_uchar buf (Uchar.of_int n)

  let decimal_code s =
    let n = int_of_string s in
    if n > 255 then raise (SyntaxError (Printf.sprintf
      "illegal escape \\%s: a character code has at most 255" s));
    n

  let escape = function
    | 'n' -> 10 | 't' -> 9 | 'r' -> 13 | 'b' -> 8 | c -> Char.code c

  (* Formatter side channel (mcamlfmt): when [record_comments] is set,
     every comment is appended to [comments] (reverse order) as
     (start offset, end offset, full text including the delimiters).
     Tokens are unaffected; the compiler leaves recording off. *)
  let record_comments = ref false
  let comments : (int * int * string) list ref = ref []
}

let white = [' ' '\t']+
let newline = '\r' | '\n' | "\r\n"
(* No leading '-' here: longest-match made `x-1` lex as `x` `INT(-1)`
   (a parse error). Negation is the parser's job now — a unary MINUS
   production folds literals and desugars the rest to `0 - e`. *)
let int = ['0'-'9']+
let float = ['0'-'9']+ '.' ['0'-'9']*
let id = ['a'-'z' 'A'-'Z' '_'] ['a'-'z' 'A'-'Z' '0'-'9' '_']*
let selector = '@' ['a' 'e' 'p' 'r' 's'] ('[' [^ ']']* ']')?
let hex = ['0'-'9' 'a'-'f' 'A'-'F']
let digit = ['0'-'9']
let tyvar = '\'' ['a'-'z' 'A'-'Z' '0'-'9' '_']*  (* G4: decl-side type variable, e.g. 'a — §13.11 decision 3 *)

rule token = parse
  | white    { token lexbuf }
  | newline  { next_line lexbuf; token lexbuf }
  
  (* FIX: Ignore comments *)
  | "(*"     { let start = Lexing.lexeme_start lexbuf in
               let opening = lexbuf.lex_start_p in
               let buf = Buffer.create 64 in
               Buffer.add_string buf "(*";
               read_comment opening 1 buf lexbuf;
               if !record_comments then
                 comments := (start, Lexing.lexeme_end lexbuf,
                              Buffer.contents buf) :: !comments;
               token lexbuf }

  | int      { INT (int_of_string (Lexing.lexeme lexbuf)) }
  | float    { FLOAT (float_of_string (Lexing.lexeme lexbuf)) }
  | "true"   { TRUE }
  | "false"  { FALSE }
  | "let"    { LET }
  | "in"     { IN }
  | "if"     { IF }
  | "then"   { THEN }
  | "else"   { ELSE }
  | "fun"    { FUN }
  | "val"    { VAL }
  | "pub"    { PUB }
  | "cmd!"   { CMD }
  | "ref"    { REF }
  | "for"    { FOR }
  | "to"     { TO }
  | "do"     { DO }
  | "done"   { DONE }
  | "int"    { T_INT }
  | "float"  { T_FLOAT }
  | "bool"   { T_BOOL }
  | "unit"   { T_UNIT }
  | "sel"    { T_SEL }
  | "pos"    { T_POS }
  | "arr"    { T_ARR }
  | "mat"    { T_MAT }
  | "list"   { T_LIST }
  | "array"  { T_ARRAY }
  | "region" { REGION }
  | "type"   { TYPE }
  | "match"  { MATCH }
  | "with"   { WITH }
  | "of"     { OF }
  | "and"    { ANDKW }
  | "rec"    { REC }
  | "when"   { WHEN }
  | "mutable" { MUTABLE }
  | "as"     { AS }
  | "function" { FUNCTION }
  | "while"  { WHILE }
  | "downto" { DOWNTO }
  | "begin"  { BEGIN }
  | "end"    { END }
  | "land"   { BITOP Ast.Land }
  | "lor"    { BITOP Ast.Lor }
  | "lxor"   { BITOP Ast.Lxor }
  | "lsl"    { SHIFTOP Ast.Lsl }
  | "lsr"    { SHIFTOP Ast.Lsr }
  | "asr"    { SHIFTOP Ast.Asr }
  | "lnot"   { LNOT }
  | "mod"    { MOD }
  | "assert" { ASSERT }
  | "->"     { ARROW }
  | "<-"     { LARROW }
  | selector { SELECTOR (Lexing.lexeme lexbuf) }
  (* `xs @append_me`: a selector never runs on into a word, so this is
     list append; give back everything after the `@`. *)
  | '@' ['a' 'e' 'p' 'r' 's'] ['a'-'z' 'A'-'Z' '0'-'9' '_']+
             { let start = lexbuf.lex_start_p in
               lexbuf.lex_curr_pos <- lexbuf.lex_start_pos + 1;
               lexbuf.lex_curr_p <- { start with pos_cnum = start.pos_cnum + 1 };
               AT }
  | "@"      { AT }
  | "@@"     { ATAT }
  | "~"      { TILDE }
  | "^"      { CARET }
  | "|>"     { PIPE }
  | "[|"     { LBAR }
  | "|]"     { RBAR }
  | ".["     { DOTBRACK }
  | "["      { LBRACK }
  | "]"      { RBRACK }
  | "("      { LPAREN }
  | ")"      { RPAREN }
  (* D8: record braces + field-access dot. Safe w.r.t. floats: ocamllex
     longest-match keeps `0.5` a FLOAT token (digits '.' digits* beats
     INT then DOT); selector dots only occur inside the bracketed part
     of the selector token. *)
  | "{"      { LBRACE }
  | "}"      { RBRACE }
  | "."      { DOT }
  | ","      { COMMA }
  | "::"     { CONS }
  | ":"      { COLON }
  | ";"      { SEMICOLON }
  | "="      { EQUAL }
  (* Float binops (OCaml-style dotted operators) must be matched before
     the bare PLUS/MINUS/TIMES/DIV rules below — ocamllex picks the
     longest match, so this ordering is defensive, not load-bearing. *)
  | "+."     { PLUSDOT }
  | "-."     { MINUSDOT }
  | "*."     { TIMESDOT }
  | "/."     { DIVDOT }
  | "+"      { PLUS }
  | "-"      { MINUS }
  | "*"      { TIMES }
  | "/"      { DIV }
  | "%"      { PERCENT }
  | "<"      { LT }
  | ">"      { GT }
  | "<="     { LEQ }
  | ">="     { GEQ }
  | "!="     { NEQ }
  | "<>"     { LTGT }
  | "&&"     { AND }
  | "||"     { OR }
  | "|"      { BAR }
  | ":="     { COLEQ }
  | "!"      { BANG }
  | id       { ID (Lexing.lexeme lexbuf) }
  (* `Array.make` and the like: one name each. *)
  | ("Array." | "String." | "Char." | "Printf." | "Stdlib.") ['a'-'z'] ['a'-'z' 'A'-'Z' '0'-'9' '_']*
             { ID (Lexing.lexeme lexbuf) }
  | tyvar    { TYVAR (Lexing.lexeme lexbuf) }
  (* A char: its code, 0-255. The source is UTF-8, so the ones from 128
     on are two bytes. *)
  | '\'' ([^ '\\' '\'' '\n' '\r' '\128'-'\255'] as c) '\''
             { CHAR (Char.code c) }
  | '\'' (['\194' '\195'] as a) (['\128'-'\191'] as b) '\''
             { CHAR ((Char.code a - 192) * 64 + Char.code b - 128) }
  | "'\\" (['\\' '\'' '"' 'n' 't' 'b' 'r' ' '] as c) '\''
             { CHAR (escape c) }
  | "'\\" (digit digit digit as s) '\''  { CHAR (decimal_code s) }
  | "'\\x" (hex hex as s) '\''  { CHAR (int_of_string ("0x" ^ s)) }
  | '\'' ['\196'-'\244'] ['\128'-'\191']+ '\''
             { raise (SyntaxError
                 "a character literal is one of the 256 codes of Latin-1; \
                  use a string for other characters") }
  | '"'      { let start = lexbuf.lex_start_p in
               let tok = read_string (Buffer.create 17) lexbuf in
               (* report the literal at its opening quote *)
               lexbuf.lex_start_p <- start;
               tok }
  | _ { raise (SyntaxError ("Unexpected char: " ^ Lexing.lexeme lexbuf)) }
  | eof      { EOF }

(* String Reader *)
and read_string buf = parse
  | '"'       { STRING (Buffer.contents buf) }
  | '\\' '/'  { Buffer.add_char buf '/'; read_string buf lexbuf }
  | '\\' '"'  { Buffer.add_char buf '"'; read_string buf lexbuf }
  | '\\' '\\' { Buffer.add_char buf '\\'; read_string buf lexbuf }
  | '\\' 'b'  { Buffer.add_char buf '\b'; read_string buf lexbuf }
  | '\\' 'f'  { Buffer.add_char buf '\012'; read_string buf lexbuf }
  | '\\' 'n'  { Buffer.add_char buf '\n'; read_string buf lexbuf }
  | '\\' 'r'  { Buffer.add_char buf '\r'; read_string buf lexbuf }
  | '\\' 't'  { Buffer.add_char buf '\t'; read_string buf lexbuf }
  | '\\' ([' ' '\''] as c)  { Buffer.add_char buf c; read_string buf lexbuf }
  | '\\' (digit digit digit as s)
      { add_char_code buf (decimal_code s); read_string buf lexbuf }
  | "\\x" (hex hex as s)
      { add_char_code buf (int_of_string ("0x" ^ s)); read_string buf lexbuf }
  | "\\u{" (hex+ as s) '}'
      { (match int_of_string_opt ("0x" ^ s) with
         | Some n when Uchar.is_valid n -> add_char_code buf n
         | _ -> raise (SyntaxError ("illegal escape \\u{" ^ s ^ "}")));
        read_string buf lexbuf }
  (* the line goes on after the next line's indentation *)
  | '\\' ('\n' | "\r\n") [' ' '\t']*
      { bump_lines lexbuf; read_string buf lexbuf }
  | [^ '"' '\\']+ { Buffer.add_string buf (Lexing.lexeme lexbuf); bump_lines lexbuf; read_string buf lexbuf }
  | _ { raise (SyntaxError ("Illegal string char: " ^ Lexing.lexeme lexbuf)) }
  | eof { raise (SyntaxError ("String not terminated")) }

(* The rest of a comment. Comments nest, and a string or a quoted
   character inside one hides the delimiters it contains, as in OCaml.
   [opening] is where the outermost comment starts; errors point there. *)
and read_comment opening depth buf = parse
  | "(*"     { Buffer.add_string buf "(*";
               read_comment opening (depth + 1) buf lexbuf }
  | "*)"     { Buffer.add_string buf "*)";
               if depth > 1 then read_comment opening (depth - 1) buf lexbuf }
  | '"'      { Buffer.add_char buf '"';
               comment_string opening buf lexbuf;
               read_comment opening depth buf lexbuf }
  | "'\"'" | "'\\" ['\\' '"' '\'' 'n' 't' 'b' 'r' ' '] "'"
             { Buffer.add_string buf (Lexing.lexeme lexbuf);
               read_comment opening depth buf lexbuf }
  | newline  { Buffer.add_string buf (Lexing.lexeme lexbuf);
               next_line lexbuf; read_comment opening depth buf lexbuf }
  | _        { Buffer.add_string buf (Lexing.lexeme lexbuf);
               read_comment opening depth buf lexbuf }
  | eof      { lexbuf.lex_start_p <- opening;
               raise (SyntaxError ("Comment not terminated")) }

and comment_string opening buf = parse
  | '"'      { Buffer.add_char buf '"' }
  | '\\' ['\\' '"']
             { Buffer.add_string buf (Lexing.lexeme lexbuf);
               comment_string opening buf lexbuf }
  | newline  { Buffer.add_string buf (Lexing.lexeme lexbuf);
               next_line lexbuf; comment_string opening buf lexbuf }
  | _        { Buffer.add_string buf (Lexing.lexeme lexbuf);
               comment_string opening buf lexbuf }
  | eof      { lexbuf.lex_start_p <- opening;
               raise (SyntaxError
                 "Comment not terminated: a string inside it has no closing \"") }

{
  let read = token
}
