
(* The type of tokens. *)

type token = 
  | WITH
  | WHILE
  | WHEN
  | VAL
  | T_UNIT
  | T_SEL
  | T_POS
  | T_MAT
  | T_LIST
  | T_INT
  | T_FLOAT
  | T_BOOL
  | T_ARRAY
  | T_ARR
  | TYVAR of (string)
  | TYPE
  | TRUE
  | TO
  | TIMESDOT
  | TIMES
  | TILDE
  | THEN
  | STRING of (string)
  | SHIFTOP of (Ast.bitop)
  | SEMICOLON
  | SELECTOR of (string)
  | RPAREN
  | REGION
  | REF
  | REC
  | RBRACK
  | RBRACE
  | RBAR
  | PUB
  | PLUSDOT
  | PLUS
  | PIPE
  | PERCENT
  | OR
  | OF
  | NEQ
  | MUTABLE
  | MOD
  | MINUSDOT
  | MINUS
  | MATCH
  | LTGT
  | LT
  | LPAREN
  | LNOT
  | LET
  | LEQ
  | LBRACK
  | LBRACE
  | LBAR
  | LARROW
  | INT of (int)
  | IN
  | IF
  | ID of (string)
  | GT
  | GEQ
  | FUNCTION
  | FUN
  | FOR
  | FLOAT of (float)
  | FALSE
  | EQUAL
  | EOF
  | END
  | ELSE
  | DOWNTO
  | DOTBRACK
  | DOT
  | DONE
  | DO
  | DIVDOT
  | DIV
  | CONS
  | COMMA
  | COLON
  | COLEQ
  | CMD
  | CHAR of (int)
  | CARET
  | BITOP of (Ast.bitop)
  | BELOW_SEMI
  | BELOW_BAR
  | BEGIN
  | BAR
  | BANG
  | ATAT
  | AT
  | ASSERT
  | AS
  | ARROW
  | ANDKW
  | AND

(* This exception is raised by the monolithic API functions. *)

exception Error

(* The monolithic API. *)

val prog: (Lexing.lexbuf -> token) -> Lexing.lexbuf -> (Ast.program)
