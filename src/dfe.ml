(* dfe.ml — entry points + dead-function elimination (PRODUCTION_PLAN 4a).

   Without an entry set every emitted function is invocable from chat,
   so nothing can be dropped. With one (`MCAML_ENTRIES=f,g`, `-e f`,
   or `pub fun` in the source) only the entries and what they reach
   are kept. Two reachability walks, both rooted at the entries:

   1. [reachable_functions], over the post-Phase-2 function table
      (inline, closure_spec and monomorphize have run, so every edge
      names a concrete clone): [ICall] and [TTail] targets,
      [IClosureMake]'s lambda (a closure can only reach its code
      through the shared [apply] dispatcher, which is regenerated
      with just the reachable shapes), and any literal
      `function mcaml:NAME` in a [cmd!] string. The result restricts
      dead-val elimination to the survivors — that is what drops the
      unused lib/math.mcaml LUTs from __globals_init — and the
      closure shapes [apply] dispatches to.

   2. [sweep_files], over the final flat file list (after tick_split,
      tick_guard and dedupe, before Layout nesting): a file is kept
      iff it is a root (entry, __globals_init) or some kept file names
      it in a `function mcaml:NAME` token (plain, `with storage`,
      `return run`, `schedule`). This is the authority on files: it
      catches every per-function helper (_callN, __body, __contN,
      __armN, macro getters/setters, cons/obj/pool runtime helpers,
      apply_dispatch_N) without knowing how each is named.

   The two must agree: a function whose own file survives the sweep
   but that walk 1 called dead would have had its globals dropped, so
   [check_consistent] turns that into an internal error.

   Phase 3 still compiles every function (dead ones included) and the
   driver's entry/reset analyses still see the whole table, so every
   surviving file is byte-identical to the unpruned build's — only
   __globals_init and apply shrink. Pruning only removes files. *)

let needle = "function mcaml:"

let is_name_char c =
  (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')
  || (c >= '0' && c <= '9') || c = '_'

(* Every NAME in a `function mcaml:NAME` token of [cmd]. *)
let refs_of_cmd (cmd : string) : string list =
  let ln = String.length needle in
  let len = String.length cmd in
  let rec go i acc =
    if i > len - ln then List.rev acc
    else if String.sub cmd i ln = needle then begin
      let j = ref (i + ln) in
      while !j < len && is_name_char cmd.[!j] do incr j done;
      go !j (String.sub cmd (i + ln) (!j - i - ln) :: acc)
    end else go (i + 1) acc
  in
  go 0 []

let instr_targets (i : Cfg.instr) : string list =
  match i with
  | Cfg.ICall (_, f, _) -> [f]
  | Cfg.IClosureMake (_, f, _) -> [f]
  | Cfg.ICommand c -> refs_of_cmd c
  | _ -> []

(* Walk 1. Entries must be in [fn_table]; unknown names are the
   driver's job to reject first. *)
let reachable_functions (fn_table : (string, Cfg.cfg_func) Hashtbl.t)
    (entries : string list) : (string, unit) Hashtbl.t =
  let seen : (string, unit) Hashtbl.t = Hashtbl.create 64 in
  let rec visit name =
    if not (Hashtbl.mem seen name) then
      match Hashtbl.find_opt fn_table name with
      | None -> ()   (* a cmd! naming something outside the program *)
      | Some cfg ->
          Hashtbl.add seen name ();
          List.iter (fun i -> List.iter visit (instr_targets i))
            cfg.Cfg.preheader_instrs;
          Array.iter (fun (b : Cfg.block) ->
            List.iter (fun i -> List.iter visit (instr_targets i))
              b.Cfg.instrs;
            match b.Cfg.term with
            | Cfg.TTail (f, _) -> visit f
            | _ -> ()) cfg.Cfg.blocks
  in
  List.iter visit entries;
  seen

(* The function table restricted to [live] (for Deadval). *)
let restrict (fn_table : (string, Cfg.cfg_func) Hashtbl.t)
    (live : (string, unit) Hashtbl.t) : (string, Cfg.cfg_func) Hashtbl.t =
  let t = Hashtbl.create (Hashtbl.length live) in
  Hashtbl.iter (fun k v -> if Hashtbl.mem live k then Hashtbl.replace t k v)
    fn_table;
  t

(* Walk 2. Keeps the input order. *)
let sweep_files ~(roots : string list)
    (files : (string * string list) list) : (string * string list) list =
  let by_name : (string, string list) Hashtbl.t = Hashtbl.create 256 in
  List.iter (fun (n, cmds) ->
    if not (Hashtbl.mem by_name n) then Hashtbl.add by_name n cmds) files;
  let kept : (string, unit) Hashtbl.t = Hashtbl.create 256 in
  let rec visit n =
    if not (Hashtbl.mem kept n) then
      match Hashtbl.find_opt by_name n with
      | None -> ()
      | Some cmds ->
          Hashtbl.add kept n ();
          List.iter (fun c -> List.iter visit (refs_of_cmd c)) cmds
  in
  List.iter visit roots;
  List.filter (fun (n, _) -> Hashtbl.mem kept n) files

let check_consistent ~(functions : string list)
    (live : (string, unit) Hashtbl.t)
    (files : (string * string list) list) : unit =
  List.iter (fun f ->
    if List.mem_assoc f files && not (Hashtbl.mem live f) then
      failwith
        (Printf.sprintf
           "mcaml: internal: dead-function elimination: '%s' is \
            referenced by a kept file but was not found reachable" f))
    functions

(* `MCAML_ENTRIES=f,g` and every `-e f` / `--entry f` / `--entry=f`
   argument (each comma-separable), in order, duplicates removed. *)
let split_names (s : string) : string list =
  String.split_on_char ',' s
  |> List.map String.trim
  |> List.filter (fun s -> s <> "")

let requested_entries (argv : string list) : string list =
  let from_env =
    match Sys.getenv_opt "MCAML_ENTRIES" with
    | Some s -> split_names s
    | None -> []
  in
  let rec walk acc = function
    | [] -> List.rev acc
    | ("-e" | "--entry") :: v :: rest -> walk (List.rev_append (split_names v) acc) rest
    | a :: rest when String.starts_with ~prefix:"--entry=" a ->
        let v = String.sub a 8 (String.length a - 8) in
        walk (List.rev_append (split_names v) acc) rest
    | _ :: rest -> walk acc rest
  in
  let all = from_env @ walk [] argv in
  List.fold_left (fun acc n -> if List.mem n acc then acc else acc @ [n])
    [] all
