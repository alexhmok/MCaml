(* cli.ml — the one command-line parser (main.ml used to walk argv
   three times, once per option, and the walkers disagreed on inputs
   like `-o -e main prog.mcaml`).

     -o DIR                     output directory
     -e F[,G…] | --entry F[,G…] | --entry=F[,G…]
                                entry functions (4a; repeatable)
     PATH                       input file (the last one wins)

   Any other argument starting with '-' is ignored, as before. An
   option's value is the next argument and must not itself start with
   '-'; a missing value, or an entry list with no names in it (`-e ''`,
   `-e ' , '`), is an error (Failure, which main.ml reports with exit
   2) — silently building without an entry set would emit an unpruned
   pack the user did not ask for. *)

type t = {
  out_dir : string option;
  input : string option;
  entries : string list;   (* in order, duplicates kept *)
}

let split_names (s : string) : string list =
  String.split_on_char ',' s
  |> List.map String.trim
  |> List.filter (fun s -> s <> "")

let entry_names (opt : string) (v : string) : string list =
  match split_names v with
  | [] ->
      failwith
        (Printf.sprintf
           "mcaml: %s expects a comma-separated list of function names, \
            got '%s'" opt v)
  | names -> names

let parse (args : string list) : t =
  let value opt = function
    | v :: rest when not (String.starts_with ~prefix:"-" v) -> (v, rest)
    | v :: _ ->
        failwith (Printf.sprintf "mcaml: %s expects a value, got '%s'" opt v)
    | [] -> failwith (Printf.sprintf "mcaml: %s expects a value" opt)
  in
  let rec walk acc = function
    | [] -> { acc with entries = List.rev acc.entries }
    | "-o" :: rest ->
        let d, rest = value "-o" rest in
        walk { acc with out_dir = Some d } rest
    | ("-e" | "--entry" as opt) :: rest ->
        let v, rest = value opt rest in
        walk { acc with entries = List.rev_append (entry_names opt v) acc.entries }
          rest
    | a :: rest when String.starts_with ~prefix:"--entry=" a ->
        let v = String.sub a 8 (String.length a - 8) in
        walk { acc with entries =
                          List.rev_append (entry_names "--entry" v) acc.entries }
          rest
    | a :: rest when a <> "" && a.[0] <> '-' ->
        walk { acc with input = Some a } rest
    | _ :: rest -> walk acc rest
  in
  walk { out_dir = None; input = None; entries = [] } args

(* MCAML_ENTRIES: unset or empty = no entries; set but naming no
   function (" , ") is an error, like `-e ' , '`. *)
let env_entries () : string list =
  match Sys.getenv_opt "MCAML_ENTRIES" with
  | None | Some "" -> []
  | Some v -> entry_names "MCAML_ENTRIES" v
