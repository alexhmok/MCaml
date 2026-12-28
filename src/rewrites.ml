(* rewrites.ml — MCAML_REWRITES=<dir>: splice verified replacements of
   generated files into a build.

   [verify/mcequiv.py accept] proves a rewritten .mcfunction file
   equivalent to the compiler's own (built with MCAML_NO_TICK_SPLIT=1
   MCAML_NO_TICK_GUARD=1, i.e. exactly the files this pass sees), then
   recompiles with this variable. The replacement happens BEFORE tick_split
   and the scheduler, so cuts, checkpoints and their prices are computed
   from the rewritten code; replacing files in a finished build would keep
   the old ones.

   A rewrite may only call functions the original file calls. The driver
   decides from the CFG which functions are recursive and need a
   checkpoint, so a new call could close a cycle it does not know about. *)

let read_lines path =
  let ic = open_in_bin path in
  Fun.protect ~finally:(fun () -> close_in ic) (fun () ->
    let rec go acc =
      match input_line ic with
      | l -> go (String.trim l :: acc)
      | exception End_of_file -> List.rev acc
    in
    List.filter (fun l -> l <> "" && l.[0] <> '#') (go []))

let load dir : (string * string list) list =
  let ext = ".mcfunction" in
  (try Sys.readdir dir with Sys_error m -> failwith ("MCAML_REWRITES: " ^ m))
  |> Array.to_list
  |> List.sort compare
  |> List.filter (fun f -> Filename.check_suffix f ext)
  |> List.map (fun f ->
    (Filename.chop_suffix f ext, read_lines (Filename.concat dir f)))

let targets lines =
  List.concat_map (fun l -> List.map fst (Cost.refs l)) lines
  |> List.sort_uniq compare

(* [apply rewrites files]: every entry of [files] named in [rewrites]
   (shared helpers occur more than once) gets the new lines. *)
let apply rewrites (files : (string * string list) list) =
  List.iter (fun (name, lines) ->
    match List.assoc_opt name files with
    | None ->
        failwith (Printf.sprintf
          "MCAML_REWRITES: the program has no generated file '%s'" name)
    | Some old ->
        let known = targets old in
        List.iter (fun g ->
          if not (List.mem g known) then
            failwith (Printf.sprintf
              "MCAML_REWRITES: '%s' calls '%s', which the original does not"
              name g))
          (targets lines))
    rewrites;
  List.map (fun (name, lines) ->
    match List.assoc_opt name rewrites with
    | Some l -> (name, l)
    | None -> (name, lines)) files

let from_env () : (string * string list) list =
  match Sys.getenv_opt "MCAML_REWRITES" with
  | None | Some "" -> []
  | Some dir -> load dir
