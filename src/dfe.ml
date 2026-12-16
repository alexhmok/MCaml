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

   The two must agree: a kept file owned (codegen provenance,
   [Layout.owner]: main file, _callN, __body, __armN and their __contN
   continuations) by a function walk 1 called dead would run with its
   globals dropped, so [check_consistent] rejects it, and also asserts
   that no kept file references a missing file.

   Entries come from [Cli] (`-e`/`--entry`, MCAML_ENTRIES) and from
   `pub fun` in the top-level file only (main.ml's [resolve_entries]).

   Phase 3 still compiles every function (dead ones included) and the
   driver's entry/reset analyses still see the whole table, so every
   surviving file is byte-identical to the unpruned build's — only
   __globals_init and apply shrink. Pruning only removes files.

   Known limitation: [compute_entry_info] (the dyn-heap end-of-
   invocation reset, the region check) also still sees the whole
   table, so a declared entry that a now-pruned function calls is not
   "public" and gets no reset epilogue: `-e g` where a dropped f calls
   g leaves the objpool growing by g's allocations on every
   invocation. Same as invoking g in the unpruned build; whether
   declared entries should count as public is an open decision. *)

let needle = "function mcaml:"

let is_name_char c =
  (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')
  || (c >= '0' && c <= '9') || c = '_'

(* Every NAME in a `function mcaml:NAME` token of [cmd]. A macro target
   (`function mcaml:$(k)`, MCAML_YIELD_UNWIND's resume dispatcher) names
   no file statically and is skipped. *)
let refs_of_cmd (cmd : string) : string list =
  let ln = String.length needle in
  let len = String.length cmd in
  let rec go i acc =
    if i > len - ln then List.rev acc
    else if String.sub cmd i ln = needle then begin
      let j = ref (i + ln) in
      while !j < len && is_name_char cmd.[!j] do incr j done;
      if !j = i + ln then go !j acc
      else go !j (String.sub cmd (i + ln) (!j - i - ln) :: acc)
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

(* Every `function mcaml:NAME` written literally in a cmd! string of
   any function: such a NAME may legitimately name a function outside
   this program (another pack), so it is exempt from the dangling
   check below. *)
let user_cmd_refs (fn_table : (string, Cfg.cfg_func) Hashtbl.t)
  : (string, unit) Hashtbl.t =
  let t = Hashtbl.create 16 in
  let note = function
    | Cfg.ICommand c ->
        List.iter (fun n -> Hashtbl.replace t n ()) (refs_of_cmd c)
    | _ -> ()
  in
  Hashtbl.iter (fun _ (cfg : Cfg.cfg_func) ->
    List.iter note cfg.Cfg.preheader_instrs;
    Array.iter (fun (b : Cfg.block) -> List.iter note b.Cfg.instrs)
      cfg.Cfg.blocks) fn_table;
  t

(* The two walks must agree, checked on the kept files:
   - every kept file owned by a function ([owner], from codegen
     provenance — main files, _callN, __body, __armN, and their
     __contN continuations) belongs to a function walk 1 found live;
     otherwise its globals may have been dropped. The way to get here
     is a cmd! naming a compiler-generated helper of an unreachable
     function (`cmd! "function mcaml:g__cont1"`), so the message says so;
   - no kept file references a missing file, except for names written
     literally in a cmd! (see [user_cmd_refs]). *)
let check_consistent ~(owner : string -> string option)
    ~(user_refs : (string, unit) Hashtbl.t)
    (live : (string, unit) Hashtbl.t)
    (files : (string * string list) list) : unit =
  let present : (string, unit) Hashtbl.t = Hashtbl.create 256 in
  List.iter (fun (n, _) -> Hashtbl.replace present n ()) files;
  List.iter (fun (n, cmds) ->
    (match owner n with
     | Some f when not (Hashtbl.mem live f) ->
         failwith
           (Printf.sprintf
              "mcaml: dead-function elimination: kept file '%s' belongs \
               to function '%s', which is not reachable from the entries \
               (does a cmd! name a compiler-generated helper? name the \
               function itself, or add it to the entries)" n f)
     | _ -> ());
    List.iter (fun c ->
      List.iter (fun r ->
        if not (Hashtbl.mem present r) && not (Hashtbl.mem user_refs r) then
          failwith
            (Printf.sprintf
               "mcaml: internal: dead-function elimination left '%s' \
                referencing missing function file '%s'" n r))
        (refs_of_cmd c)) cmds) files
