exception SyntaxError of string
val next_line : Lexing.lexbuf -> unit
val record_comments : bool ref
val comments : (int * int * string) list ref
val __ocaml_lex_tables : Lexing.lex_tables
val read : Lexing.lexbuf -> Parser.token
val token : Lexing.lexbuf -> Parser.token
val __ocaml_lex_token_rec : Lexing.lexbuf -> int -> Parser.token
val read_string : Buffer.t -> Lexing.lexbuf -> Parser.token
val __ocaml_lex_read_string_rec :
  Buffer.t -> Lexing.lexbuf -> int -> Parser.token
val read_comment : int -> Buffer.t -> Lexing.lexbuf -> Parser.token
val __ocaml_lex_read_comment_rec :
  int -> Buffer.t -> Lexing.lexbuf -> int -> Parser.token
