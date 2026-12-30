(* cli.ml — the one command-line parser (main.ml used to walk argv
   three times, once per option, and the walkers disagreed on inputs
   like `-o -e main prog.mcaml`).

     -o DIR                     output directory
     -e F[,G…] | --entry F[,G…] | --entry=F[,G…]
                                entry functions (4a; repeatable)
     --chain-limit N | --chain-limit=N
                                command-chain limit of the target world
     -w SPEC | -w=SPEC          warnings to report (warn.ml; repeatable)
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
  chain_limit : int option;
  warnings : string list;  (* -w values, in order *)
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

(* The game rule is a Java int, so anything above int32 can't be a real
   limit. Plain decimal only: int_of_string alone would take 0x10. *)
let chain_limit_value (opt : string) (v : string) : int =
  let digits = v <> "" && String.for_all (fun c -> c >= '0' && c <= '9') v in
  match if digits then int_of_string_opt v else None with
  | Some n when n >= 1 && n <= 0x7fffffff -> n
  | _ ->
      failwith
        (Printf.sprintf
           "mcaml: %s expects a whole number from 1 to 2147483647, got '%s'"
           opt v)

let parse (args : string list) : t =
  let value opt = function
    | v :: rest when not (String.starts_with ~prefix:"-" v) -> (v, rest)
    | v :: _ ->
        failwith (Printf.sprintf "mcaml: %s expects a value, got '%s'" opt v)
    | [] -> failwith (Printf.sprintf "mcaml: %s expects a value" opt)
  in
  let rec walk acc = function
    | [] -> { acc with entries = List.rev acc.entries;
                       warnings = List.rev acc.warnings }
    | "-w" :: rest ->
        let v, rest = value "-w" rest in
        walk { acc with warnings = v :: acc.warnings } rest
    | a :: rest when String.starts_with ~prefix:"-w=" a ->
        walk { acc with warnings =
                          String.sub a 3 (String.length a - 3) :: acc.warnings }
          rest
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
    | "--chain-limit" :: rest ->
        let v, rest = value "--chain-limit" rest in
        walk { acc with chain_limit =
                          Some (chain_limit_value "--chain-limit" v) } rest
    | a :: rest when String.starts_with ~prefix:"--chain-limit=" a ->
        let v = String.sub a 14 (String.length a - 14) in
        walk { acc with chain_limit =
                          Some (chain_limit_value "--chain-limit" v) } rest
    | a :: rest when a <> "" && a.[0] <> '-' ->
        walk { acc with input = Some a } rest
    | _ :: rest -> walk acc rest
  in
  walk { out_dir = None; input = None; entries = []; chain_limit = None;
         warnings = [] } args

(* MCAML_ENTRIES: unset or empty = no entries; set but naming no
   function (" , ") is an error, like `-e ' , '`. *)
let env_entries () : string list =
  match Sys.getenv_opt "MCAML_ENTRIES" with
  | None | Some "" -> []
  | Some v -> entry_names "MCAML_ENTRIES" v

(* MCAML_CHAIN_LIMIT: unset or empty = not given. *)
(* Ignoring it would silently build with the other scheduler. *)
let reject_removed_settings () : unit =
  if Sys.getenv_opt "MCAML_YIELD_UNWIND" = Some "0" then
    failwith
      "mcaml: MCAML_YIELD_UNWIND=0 is no longer supported: the old tick \
       guard was removed. Unset it, or set MCAML_NO_TICK_GUARD=1 for a \
       build that never pauses."

let env_chain_limit () : int option =
  match Sys.getenv_opt "MCAML_CHAIN_LIMIT" with
  | None | Some "" -> None
  | Some v -> Some (chain_limit_value "MCAML_CHAIN_LIMIT" v)
