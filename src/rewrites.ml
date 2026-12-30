(* rewrites.ml — MCAML_REWRITES=<dir>: splice verified replacements of
   generated files into a build.

   [verify/mcequiv.py accept] proves a rewritten .mcfunction file
   equivalent to the compiler's own (built with MCAML_NO_TICK_SPLIT=1
   MCAML_NO_TICK_GUARD=1, i.e. exactly the files this pass sees), then
   recompiles with this variable. The replacement happens BEFORE tick_split
   and the scheduler, so cuts, checkpoints and their prices are computed
   from the rewritten code; replacing files in a finished build would keep
   the old ones.

   A rewrite may bring private files of its own, named
   <generated file>__<name>, and call them or anything the program has. The
   driver decided from the CFG which functions need a checkpoint, so
   [apply] looks for the loops and recursions the new code adds and returns
   them for the scheduler. *)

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

let fail fmt = Printf.ksprintf (fun m -> failwith ("MCAML_REWRITES: " ^ m)) fmt

(* The generated file a new private file belongs to: the longest one it
   extends by "__". *)
let base_of files name =
  List.fold_left (fun best (f, _) ->
    let p = f ^ "__" in
    let lp = String.length p in
    if String.length name > lp && String.sub name 0 lp = p
       && (match best with
           | Some b -> String.length f > String.length b
           | None -> true)
    then Some f else best) None files

(* Names later passes give to files of their own. *)
let reserved name =
  Yield_unwind.private_suffix name <> None
  || List.exists (Cost.contains name) [ "__cont"; "__yield" ]

(* Which of [changed] lie on a cycle of calls that passes through no file
   of [stop] (those already have a checkpoint). Before the rewrite there was
   no such cycle, so every new one contains a changed file. *)
let unguarded_cycles ~stop ~changed files =
  let tbl = Hashtbl.create 256 in
  List.iter (fun (f, c) ->
    if not (Hashtbl.mem tbl f) then Hashtbl.add tbl f (targets c)) files;
  let next f =
    match Hashtbl.find_opt tbl f with
    | Some gs -> List.filter (fun g -> not (List.mem g stop)) gs
    | None -> []
  in
  List.filter (fun f ->
    let seen = Hashtbl.create 32 in
    let rec reaches g =
      g = f
      || (not (Hashtbl.mem seen g)
          && (Hashtbl.replace seen g (); List.exists reaches (next g)))
    in
    (not (List.mem f stop)) && List.exists reaches (next f)) changed

(* A paused loop comes back with the [param_N] its own file mentions
   (Yield_unwind); between ticks a player may have set the others. *)
let check_params ~added files name =
  let params c =
    List.concat_map (fun l ->
      String.split_on_char ' ' l
      |> List.filter (fun w -> String.length w > 6 && String.sub w 0 6 = "param_")) c
  in
  let rec go seen f =
    if List.mem f seen then seen
    else
      match List.assoc_opt f files with
      | None -> seen
      | Some c ->
          List.iter (fun p ->
            if not (List.mem p (params (List.assoc name files))) then
              fail "the loop '%s' must mention %s, which '%s' uses" name p f)
            (params c);
          List.fold_left go (f :: seen)
            (List.filter (fun g -> List.mem g added) (targets c))
  in
  ignore (go [] name)

(* [apply ~guarded rewrites files]: every entry of [files] named in
   [rewrites] (shared helpers occur more than once) gets the new lines, new
   files are added. Also returns the files that need a checkpoint now, with
   their length ([guarded]: the functions that have one). *)
let apply ~guarded rewrites (files : (string * string list) list) =
  let added =
    List.filter (fun (n, _) -> not (List.mem_assoc n files)) rewrites in
  List.iter (fun (n, _) ->
    match base_of files n with
    | None ->
        fail "the program has no generated file '%s' (a new one must be \
              called <generated file>__<name>)" n
    | Some b ->
        if reserved n then fail "the name '%s' is reserved for the compiler" n;
        Layout.register_rewrite ~base:b n) added;
  let files' =
    List.map (fun (name, lines) ->
      match List.assoc_opt name rewrites with
      | Some l -> (name, l)
      | None -> (name, lines)) files
    @ added
  in
  List.iter (fun (name, lines) ->
    List.iter (fun g ->
      if not (List.mem_assoc g files') then
        fail "'%s' calls '%s', which does not exist" name g) (targets lines))
    rewrites;
  let stop = List.map (Tick_budget.entry_file_name files') guarded in
  let loops = unguarded_cycles ~stop ~changed:(List.map fst rewrites) files' in
  (* The scheduler puts the checkpoint of [f] into [f__body] if there is one:
     a loop through [f] itself would run past it. *)
  List.iter (fun f ->
    let e = Tick_budget.entry_file_name files' f in
    if e <> f then fail "'%s' may not become a loop: put the loop in '%s'" f e)
    loops;
  List.iter (check_params ~added:(List.map fst added) files') loops;
  (files', List.map (fun f -> (f, List.length (List.assoc f files'))) loops)

let from_env () : (string * string list) list =
  match Sys.getenv_opt "MCAML_REWRITES" with
  | None | Some "" -> []
  | Some dir -> load dir
