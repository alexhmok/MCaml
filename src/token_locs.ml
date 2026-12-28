(* token_locs.ml — [Lexer.read] that also records where each name and
   string token is (Srcloc.note_name). The parser stores the token's own
   string in the AST, so the position can be looked up from there. *)
let read (lb : Lexing.lexbuf) : Parser.token =
  let tok = Lexer.read lb in
  (match tok with
   | Parser.ID s | Parser.STRING s ->
       Srcloc.note_name s (Srcloc.of_lexpos lb.Lexing.lex_start_p)
   | _ -> ());
  tok
