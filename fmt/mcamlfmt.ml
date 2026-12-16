(* mcamlfmt — format MCaml source files.

     mcamlfmt FILE...           print the formatted file(s) to stdout
     mcamlfmt --write FILE...   rewrite the files in place
     mcamlfmt --check FILE...   exit 1 if any file is not formatted
     mcamlfmt --verify FILE...  exit 1 unless formatting each file keeps
                                its AST and comments and is idempotent
     mcamlfmt                   (no FILE) read stdin, print to stdout

   --width N sets the line width (default 80). Exit 2 on a file that
   does not parse. *)

let read_file path =
  let ic = open_in_bin path in
  Fun.protect ~finally:(fun () -> close_in ic) (fun () ->
      really_input_string ic (in_channel_length ic))

let write_file path s =
  let oc = open_out_bin path in
  Fun.protect ~finally:(fun () -> close_out oc) (fun () -> output_string oc s)

type mode = Print | Write | Check | Verify

let () =
  let mode = ref Print in
  let width = ref 80 in
  let files = ref [] in
  let rec args = function
    | [] -> ()
    | "--write" :: r -> mode := Write; args r
    | "--check" :: r -> mode := Check; args r
    | "--verify" :: r -> mode := Verify; args r
    | "--width" :: n :: r -> width := int_of_string n; args r
    | ("-h" | "--help") :: _ ->
        print_string
          "usage: mcamlfmt [--write | --check | --verify] [--width N] [FILE...]\n";
        exit 0
    | f :: r -> files := f :: !files; args r
  in
  args (List.tl (Array.to_list Sys.argv));
  let files = List.rev !files in
  let status = ref 0 in
  let one name text =
    match
      if !mode = Verify then (Mcfmt.verify ~width:!width text, "")
      else ([], Mcfmt.format_string ~width:!width text)
    with
    | exception Lexer.SyntaxError m ->
        Printf.eprintf "%s: syntax error: %s\n" name m; status := 2
    | exception Parser.Error ->
        Printf.eprintf "%s: parse error\n" name; status := 2
    | exception Failure m ->
        Printf.eprintf "%s: %s\n" name m; status := 2
    | exception Mcfmt.Format_error m ->
        Printf.eprintf "%s: cannot format: %s\n" name m; status := 2
    | (errs, out) -> (
        match !mode with
        | Print -> print_string out
        | Write -> if out <> text then write_file name out
        | Check ->
            if out <> text then begin
              Printf.printf "%s: not formatted\n" name;
              if !status = 0 then status := 1
            end
        | Verify ->
            if errs <> [] then begin
              List.iter (fun e -> Printf.printf "%s: %s\n" name e) errs;
              if !status = 0 then status := 1
            end)
  in
  (match files with
   | [] ->
       if !mode = Write then (prerr_endline "mcamlfmt: --write needs FILE"; exit 2);
       one "<stdin>" (In_channel.input_all stdin)
   | fs -> List.iter (fun f -> one f (read_file f)) fs);
  exit !status
