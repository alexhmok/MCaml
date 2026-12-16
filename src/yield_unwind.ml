(* yield_unwind.ml — MCAML_YIELD_UNWIND=1 (prototype, opt-in): budget
   checkpoints that may pause at ANY call depth, by unwinding the whole
   Minecraft call stack and resuming it on a later tick.

   The problem. A tick_guard yield (`schedule <loop> 1t`, return) leaves
   only the loop's own function: Minecraft resumes the immediate caller
   at once, which then runs on with a partial result (the README's
   "calling a long-running loop from a wrapper" hazard, PRODUCTION_PLAN
   2b). And each loop's budget is its own, so nested loops can still run
   past the per-tick budget in one chain: the cost model charges a call
   as a few commands whatever the callee loops.

   The mechanism, post-codegen at FILE level (after tick_split and
   dedupe, before Layout):

   1. Checkpoints replace tick_guard at the same loop entries. One global
      [$budget] counts down: every iteration subtracts its own cost
      (body + 2), and at [..0] the slow path [__budget_out] decides:
      a new game tick (or a budget reset by a finished entry point)
      refills [$budget] and the loop goes on; otherwise the loop yields
      through [<t>__yield], which records "re-run <t>" and schedules
      [__resume] for the next tick, then returns 1.

   2. Unwinding. A function's return VALUE carries the yield: natural
      exits return nothing (and `return run function` of such a call
      returns nothing too), a yield returns 1 (measured on vanilla
      26.3). Every non-tail call that may reach a checkpoint becomes

        execute <guards> if function mcaml:<callee> run return run
          data modify storage mcaml:sched U append value {k:"<cont>"}

      so on the normal path it is the same single command as before,
      and on a yield it records where this function must resume and
      returns a value too. Tail calls (`return run function`) already
      propagate the value. Records land in [U] innermost first.

   3. Continuations. Codegen emits a function as one flat list of
      guarded lines, so "the rest of F after call site j" is just the
      lines after it. They are cut into segments [F__s<j>] — lines up
      to and including the next call site, then
      `return run function mcaml:F__s<j+1>`. F itself is the head of
      the same chain: its lines up to and including the first site,
      then `return run function mcaml:F__s<first>`. So no line exists
      twice; the normal path pays one handoff command per site it
      passes (a site calls a function that loops, so this is noise:
      +0.12% commands on the heaviest canary suite, versus +10-18%
      generated lines when F kept a full copy). A call through a save/restore
      helper ([F_call<N>]) is resumed by [F__k<j>]: the helper's restore
      lines, then the segment. On the yield path the helper does not
      restore or pop: its frame stays on [mcaml:stk frames] for [F__k<j>].
      The helper's own call line therefore only propagates
      (`execute if function mcaml:<g> run return 1`).

   4. Resume. [__resume] (scheduled) moves [U] onto the end of the
      resume stack [R] in reverse (so the innermost record is on top),
      then runs records from the top until one yields again (stop; that
      yield scheduled the next [__resume]) or [R] is empty (done: the
      budget is released like a finished entry point's).

   Frames stay balanced: a helper's frame is popped by its [F__k<j>]
   exactly when the dispatcher returns to F, in LIFO order, as a normal
   return would have.

   Budget refills. The per-chain command count is what must stay under
   vanilla's maxCommandChainLength. [$budget] is refilled to
   MCAML_TICK_COMMANDS only (a) on the slow path when the game time
   differs from [$budget_tick] (a later tick: certainly a new chain),
   and (b) on the slow path after a finished entry point (or a finished
   resume) set [$budget_tick] to -1. Within one chain a refill can only
   follow a reset, so a chain runs at most N commands — or 2N in one
   edge case: a chain started by calling a non-entry function directly,
   which inherits the leftover budget of the chain before it.

   Not covered (prototype): recursion without a loop gets no
   checkpoint (as before); tick_split's `schedule` cuts keep their
   one-level behaviour; a scheduled resume runs as the server, so code
   using `@s`/`~` from a `cmd!` loses its executor across a pause; one
   task at a time ([U]/[R] are global). *)

let enabled () = Sys.getenv_opt "MCAML_YIELD_UNWIND" = Some "1"

let starts_with ~prefix s =
  let lp = String.length prefix in
  String.length s >= lp && String.sub s 0 lp = prefix

let ends_with ~suffix s =
  let ls = String.length suffix and n = String.length s in
  n >= ls && String.sub s (n - ls) ls = suffix

let is_digits s =
  s <> "" && String.for_all (fun c -> c >= '0' && c <= '9') s

(* First index of [sub] in [s] at or after [from], if any. *)
let find_from s sub from =
  let ls = String.length sub and n = String.length s in
  let rec go i =
    if i + ls > n then None
    else if String.sub s i ls = sub then Some i
    else go (i + 1)
  in
  go from

let contains s sub = find_from s sub 0 <> None

let fn_prefix = "function mcaml:"

let is_name_char c =
  (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')
  || (c >= '0' && c <= '9') || c = '_'

(* Every [function mcaml:NAME] in [cmd], with whether it is scheduled. *)
let refs cmd =
  let lp = String.length fn_prefix in
  let rec go i acc =
    match find_from cmd fn_prefix i with
    | None -> List.rev acc
    | Some j ->
        let k = ref (j + lp) in
        while !k < String.length cmd && is_name_char cmd.[!k] do incr k done;
        let name = String.sub cmd (j + lp) (!k - j - lp) in
        let sched = j >= 9 && String.sub cmd (j - 9) 9 = "schedule " in
        go !k ((name, sched) :: acc)
  in
  go 0 []

(* ---- runtime names ---- *)

let budget = "$budget"
let budget_tick = "$budget_tick"
let budget_now = "$budget_now"
let sched = "mcaml:sched"
let resume = "__resume"
let busy = "$busy"
let busy_file = "__busy"
let runtime_names =
  [ "__budget_out"; "__budget_refill"; resume; "__resume_merge";
    "__resume_run"; "__resume_call0"; "__resume_call"; busy_file ]

let yield_file t = t ^ "__yield"

let record_cmd k =
  Printf.sprintf
    "return run data modify storage %s U append value {k:\"%s\"}" sched k

(* ---- 4. runtime files ---- *)

let release_cmds =
  [ Printf.sprintf "scoreboard players set %s vars 0" budget;
    (* "no tick yet": game time is never negative, so the next slow
       path refills. (Not `scoreboard players reset`: sim.py does not
       model it.) *)
    Printf.sprintf "scoreboard players set %s vars -1" budget_tick ]

(* [nparams]: the most parameters any pausing loop has. A loop's record
   carries its parameters ([p0], [p1], …), restored before it runs again:
   between ticks a player sets [param_N] to call an entry point (which
   the busy guard then refuses), and that write must not reach the
   paused loop. *)
let runtime_files ~nparams =
  let n = Tick_guard.tick_commands () in
  let restore =
    List.init nparams (fun i ->
      Printf.sprintf
        "execute if data storage %s cur.p%d store result score param_%d \
         vars run data get storage %s cur.p%d" sched i i sched i)
  in
  [ ("__budget_out",
     [ Printf.sprintf
         "execute store result score %s vars run time query gametime"
         budget_now;
       Printf.sprintf
         "execute unless score %s vars = %s vars run return run function \
          mcaml:__budget_refill" budget_now budget_tick;
       "return 1" ]);
    ("__budget_refill",
     [ Printf.sprintf "scoreboard players operation %s vars = %s vars"
         budget_tick budget_now;
       Printf.sprintf "scoreboard players set %s vars %d" budget n ]);
    (resume,
     [ (* Nothing else runs inside this chain: entry points called by
          the resumed code (none are, but a loop entry re-enters its own
          file) must pass the busy guard. A yield sets it again. *)
       Printf.sprintf "scoreboard players set %s vars 0" busy;
       "function mcaml:__resume_merge";
       "execute if function mcaml:__resume_run run return 0" ]
     @ release_cmds);
    ("__resume_merge",
     [ Printf.sprintf
         "execute unless data storage %s R run data modify storage %s R \
          set value []" sched sched;
       Printf.sprintf "execute unless data storage %s U[0] run return 0"
         sched;
       Printf.sprintf
         "data modify storage %s R append from storage %s U[-1]" sched sched;
       Printf.sprintf "data remove storage %s U[-1]" sched;
       "return run function mcaml:__resume_merge" ]);
    ("__resume_run",
     [ Printf.sprintf "execute unless data storage %s R[0] run return fail"
         sched;
       Printf.sprintf
         "data modify storage %s cur set from storage %s R[-1]" sched sched;
       Printf.sprintf "data remove storage %s R[-1]" sched ]
     @ restore
     @ [ "execute if function mcaml:__resume_call0 run return 1";
       "return run function mcaml:__resume_run" ]);
    ("__resume_call0",
     [ Printf.sprintf
         "return run function mcaml:__resume_call with storage %s cur" sched ]);
    ("__resume_call", [ "$return run function mcaml:$(k)" ]) ]

(* Added by [guard_entries], after 4a's sweep (nothing calls it before
   the guards exist). *)
let busy_file_cmds =
  [ "tellraw @a {\"text\":\"[MCaml] busy: a paused run has not \
     finished yet; try again when $busy is 0\",\"color\":\"red\"}";
    "return fail" ]

(* First line of every public entry point: refuse while a run is paused. *)
let busy_guard =
  Printf.sprintf "execute if score %s vars matches 1 run return run function \
                  mcaml:%s" busy busy_file

(* ---- 1. checkpoints (replace Tick_guard.run) ---- *)

let checkpoint_prefix = Printf.sprintf "scoreboard players remove %s vars " budget

(* Commands one iteration of a loop with this body costs. *)
let iter_cost ~body_cost =
  match Tick_guard.legacy_iter_limit_override () with
  | Some l -> max 1 (Tick_guard.tick_commands () / l)
  | None -> max 1 (body_cost + Tick_guard.guard_overhead)

let checkpoint_cmds ~target ~cost =
  [ checkpoint_prefix ^ string_of_int cost;
    Printf.sprintf
      "execute if score %s vars matches ..0 if function mcaml:__budget_out \
       run return run function mcaml:%s" budget (yield_file target) ]

let yield_cmds ~target ~params =
  [ Printf.sprintf
      "execute unless data storage %s U run data modify storage %s U set \
       value []" sched sched;
    Printf.sprintf "data modify storage %s U append value {k:\"%s\"}" sched
      target ]
  @ List.map (fun i ->
      Printf.sprintf
        "execute store result storage %s U[-1].p%d int 1 run scoreboard \
         players get param_%d vars" sched i i) params
  @ [ Printf.sprintf "scoreboard players set %s vars 1" busy;
      Printf.sprintf "schedule function mcaml:%s 1t" resume;
      "return 1" ]

(* The [param_N] indices a loop file reads. *)
let params_of (cmds : string list) : int list =
  let pre = "param_" in
  let found = Hashtbl.create 8 in
  List.iter (fun c ->
    let rec go i =
      match find_from c pre i with
      | None -> ()
      | Some j ->
          let k = ref (j + String.length pre) in
          while !k < String.length c && c.[!k] >= '0' && c.[!k] <= '9' do
            incr k done;
          if !k > j + String.length pre then
            Hashtbl.replace found
              (int_of_string (String.sub c (j + 6) (!k - j - 6))) ();
          go !k
    in
    go 0) cmds;
  List.sort compare (Hashtbl.fold (fun i () acc -> i :: acc) found [])

(* tick_split's cuts as checkpoints. A cut used to end its chunk with
   `schedule function mcaml:<F>__cont<N> 1t` — always a pause, returning
   only one level, so F's caller ran on with half of F done. Now it
   charges the next chunk's cost and runs it in the same tick when the
   budget allows, else pauses like a loop does (record
   {k:"<F>__cont<N>"} plus the parameters that chunk reads). The
   checkpoint sits at the start of each chunk, cut lines become plain
   `return run function` tail calls, and a resumed chunk charges its new
   tick again. A split function's first chunk is charged the same way —
   unless F is a loop entry, whose own checkpoint already charges the
   whole body. *)
let cut_prefix = "schedule function mcaml:"

let cut_target (cmd : string) : string option =
  let suf = " 1t" in
  if starts_with ~prefix:cut_prefix cmd && ends_with ~suffix:suf cmd then
    let t = String.sub cmd (String.length cut_prefix)
        (String.length cmd - String.length cut_prefix - String.length suf) in
    match find_from t "__cont" 0 with
    | Some _ when String.for_all is_name_char t -> Some t
    | _ -> None
  else None

let chunk_cost (cmds : string list) : int =
  List.length (List.filter (fun c -> not (starts_with ~prefix:"#" c)) cmds)
  + Tick_guard.guard_overhead

let cut_checkpoints ~(loop_entries : string list)
    (files : (string * string list) list)
  : (string * string list) list * (string * string list) list =
  let tbl = Hashtbl.create 64 in
  List.iter (fun (n, c) -> Hashtbl.replace tbl n c) files;
  let yields = ref [] in
  (* A chunk's record saves every param_N its whole split function uses,
     not just the ones the chunk mentions: a cut can fall between the
     lines that stage the next call's (or the loop's next iteration's)
     param_N and the call itself, and a player writes param_N between
     ticks. *)
  let family_params target =
    let head =
      match find_from target "__cont" 0 with
      | Some j -> String.sub target 0 j
      | None -> target
    in
    let rec chunks k acc =
      match Hashtbl.find_opt tbl (Printf.sprintf "%s__cont%d" head k) with
      | Some c -> chunks (k + 1) (c @ acc)
      | None -> acc
    in
    params_of (chunks 1 (try Hashtbl.find tbl head with Not_found -> []))
  in
  let ck target =
    let c = try Hashtbl.find tbl target with Not_found -> [] in
    yields := (yield_file target,
               yield_cmds ~target ~params:(family_params target))
              :: !yields;
    checkpoint_cmds ~target ~cost:(chunk_cost c)
  in
  let heads = Hashtbl.create 16 in
  List.iter (fun (_, c) ->
    List.iter (fun l ->
      match cut_target l with
      | Some t ->
          (match find_from t "__cont" 0 with
           | Some j -> Hashtbl.replace heads (String.sub t 0 j) ()
           | None -> ())
      | None -> ()) c) files;
  (* Every chunk starts with its own checkpoint (so a chunk resumed on a
     later tick charges that tick), and a cut is a plain tail call. *)
  let chunk n =
    match find_from n "__cont" 0 with
    | Some j -> is_digits (String.sub n (j + 6) (String.length n - j - 6))
                && Hashtbl.mem heads (String.sub n 0 j)
    | None -> false
  in
  let files =
    List.map (fun (n, c) ->
      let c =
        List.map (fun l ->
          match cut_target l with
          | Some t -> "return run function mcaml:" ^ t
          | None -> l) c
      in
      let c =
        if (Hashtbl.mem heads n && not (List.mem n loop_entries)) || chunk n
        then ck n @ c else c
      in
      (n, c)) files
  in
  (files, List.rev !yields)

let checkpoints ~(guarded : (string * int) list)
    (files : (string * string list) list) : (string * string list) list =
  if Tick_guard.disabled () then files
  else
    let loop_entries =
      List.map (fun (f, _) -> Tick_guard.entry_file_name files f) guarded in
    let files, cut_ys = cut_checkpoints ~loop_entries files in
    let files, ys =
      List.fold_left (fun (acc, ys) (fname, body_cost) ->
        let target = Tick_guard.entry_file_name acc fname in
        let cmds = checkpoint_cmds ~target ~cost:(iter_cost ~body_cost) in
        let params =
          params_of (try List.assoc target acc with Not_found -> []) in
        (List.map (fun (n, c) -> if n = target then (n, cmds @ c) else (n, c))
           acc,
         (yield_file target, yield_cmds ~target ~params) :: ys))
        (files, cut_ys) guarded
    in
    let nparams =
      List.fold_left (fun m (_, c) ->
        List.fold_left (fun m l ->
          match find_from l "U[-1].p" 0 with
          | Some j ->
              let k = ref (j + 7) in
              while !k < String.length l && l.[!k] >= '0' && l.[!k] <= '9' do
                incr k done;
              max m (1 + int_of_string (String.sub l (j + 7) (!k - j - 7)))
          | None -> m) m c) 0 ys
    in
    (* The runtime comes with the first checkpoint, before 4a's
       dead-function sweep: checkpoints call __budget_out and yields
       schedule __resume, so the sweep must see them. *)
    files @ List.rev ys @ (if ys = [] then [] else runtime_files ~nparams)

(* ---- 2/3. may-yield analysis, call-site rewrite, continuations ---- *)

(* A non-tail call line: [Some (guards, callee, with_suffix)] where
   [guards] is the execute subcommand text ("" when unguarded) and
   [with_suffix] the " with storage S P" tail ("" if none). *)
let parse_call (cmd : string) : (string * string * string) option =
  if starts_with ~prefix:"$" cmd || starts_with ~prefix:"#" cmd then None
  else if contains cmd "return run" || contains cmd "schedule " then None
  else
    let split_callee rest =
      let k = ref 0 in
      while !k < String.length rest && is_name_char rest.[!k] do incr k done;
      (String.sub rest 0 !k,
       String.sub rest !k (String.length rest - !k))
    in
    let lp = String.length fn_prefix in
    if starts_with ~prefix:fn_prefix cmd then
      let callee, tail =
        split_callee (String.sub cmd lp (String.length cmd - lp)) in
      Some ("", callee, tail)
    else if starts_with ~prefix:"execute " cmd then
      match find_from cmd (" run " ^ fn_prefix) 0 with
      | None -> None
      | Some j ->
          let guards = String.sub cmd 8 (j - 8) in
          if contains (" " ^ guards ^ " ") " run " then None
          else
            let s = j + 5 + lp in
            let callee, tail =
              split_callee (String.sub cmd s (String.length cmd - s)) in
            Some (guards, callee, tail)
    else None

let is_helper name =
  match find_from name "_call" 0 with
  | None -> false
  | Some _ ->
      (* the LAST "_call" must be followed by digits only *)
      let rec last i acc =
        match find_from name "_call" i with
        | None -> acc
        | Some j -> last (j + 1) (Some j)
      in
      (match last 0 None with
       | Some j -> is_digits (String.sub name (j + 5) (String.length name - j - 5))
       | None -> false)

let is_comment c = starts_with ~prefix:"#" c

(* Replace every exact reference to file [a] — `function mcaml:a` tokens
   and `{k:"a"}` records — by [b]. *)
let rename_refs ~a ~b (cmd : string) : string =
  let buf = Buffer.create (String.length cmd + 8) in
  let tok = fn_prefix ^ a and rec_ = "{k:\"" ^ a ^ "\"}" in
  let lt = String.length tok and lr = String.length rec_ in
  let n = String.length cmd in
  let i = ref 0 in
  while !i < n do
    if !i + lt <= n && String.sub cmd !i lt = tok
       && (!i + lt = n || not (is_name_char cmd.[!i + lt])) then begin
      Buffer.add_string buf (fn_prefix ^ b); i := !i + lt
    end else if !i + lr <= n && String.sub cmd !i lr = rec_ then begin
      Buffer.add_string buf ("{k:\"" ^ b ^ "\"}"); i := !i + lr
    end else begin
      Buffer.add_char buf cmd.[!i]; incr i
    end
  done;
  Buffer.contents buf

(* The busy guard on every public entry point. An entry that is also
   re-entered from inside (a loop's own tail call, a resume record) moves
   to [<e>__e0] behind a two-line [<e>] — the guard then runs once per
   call, not once per iteration. *)
let guard_entries ~(public_entries : string list)
    (files : (string * string list) list) : (string * string list) list =
  let files =
    if List.exists (fun e -> List.mem_assoc e files) public_entries
       && not (List.mem_assoc busy_file files)
    then files @ [ (busy_file, busy_file_cmds) ] else files
  in
  List.fold_left (fun files e ->
    if not (List.mem_assoc e files) then files
    else
      let referenced =
        List.exists (fun (_, c) ->
          List.exists (fun l -> rename_refs ~a:e ~b:"\000" l <> l) c) files
      in
      if not referenced then
        List.map (fun (n, c) -> if n = e then (n, busy_guard :: c) else (n, c))
          files
      else
        let inner = e ^ "__e0" in
        List.concat_map (fun (n, c) ->
          let c = List.map (rename_refs ~a:e ~b:inner) c in
          if n = e then
            [ (e, [ busy_guard; "return run function mcaml:" ^ inner ]);
              (inner, c) ]
          else [ (n, c) ]) files) files public_entries

let rewrite ~(public_targets : string list) ?(public_entries = [])
    (files : (string * string list) list) : (string * string list) list =
  let tbl : (string, string list) Hashtbl.t = Hashtbl.create 256 in
  List.iter (fun (n, c) -> Hashtbl.replace tbl n c) files;
  let seeds =
    List.filter_map (fun (n, c) ->
      if List.exists (starts_with ~prefix:checkpoint_prefix) c then Some n
      else None) files
  in
  if seeds = [] then files
  else begin
    (* Fixed point: a file may yield if it holds a checkpoint or calls
       (non-scheduled) a file that may yield. *)
    let may : (string, unit) Hashtbl.t = Hashtbl.create 64 in
    List.iter (fun s -> Hashtbl.replace may s ()) seeds;
    let edges =
      List.map (fun (n, c) ->
        (n, List.concat_map (fun cmd ->
               List.filter_map (fun (x, sch) ->
                 if sch || not (Hashtbl.mem tbl x) then None else Some x)
                 (refs cmd)) c)) files
    in
    let changed = ref true in
    while !changed do
      changed := false;
      List.iter (fun (n, xs) ->
        if not (Hashtbl.mem may n) && List.exists (Hashtbl.mem may) xs then begin
          Hashtbl.replace may n ();
          changed := true
        end) edges
    done;
    let may_yield n = Hashtbl.mem may n in
    (* Entry points release the budget on their natural exit (the last
       slice if tick_split cut them). *)
    let tbl_tail = Hashtbl.copy tbl in
    List.iter (fun t ->
      if may_yield t then begin
        let rec last k cur =
          let nm = Printf.sprintf "%s__cont%d" t k in
          if Hashtbl.mem tbl nm then last (k + 1) nm else cur
        in
        let f = last 1 t in
        Hashtbl.replace tbl_tail f (Hashtbl.find tbl f @ release_cmds)
      end) public_targets;
    (* Rest of a helper after its (single) call line: its restores. *)
    let helper_rest h =
      let c = Hashtbl.find tbl_tail h in
      let rec drop = function
        | [] -> failwith ("yield_unwind: helper without a call: " ^ h)
        | x :: tl -> if parse_call x <> None then tl else drop tl
      in
      drop c
    in
    let extra = ref [] in
    let out = List.map (fun (n, _) ->
      let c = Hashtbl.find tbl_tail n in
      if not (may_yield n) then (n, c)
      else begin
        let arr = Array.of_list c in
        let len = Array.length arr in
        let nwrap = ref 0 in
        (* Pass 1: which lines are yielding call sites. *)
        let sites = ref [] in
        Array.iteri (fun i cmd ->
          match parse_call cmd with
          | Some (_, x, _) when may_yield x -> sites := i :: !sites
          | Some _ | None ->
              (* Any other reference to a yielding function must be a
                 tail call (`return run function X` propagates the
                 yield); anything else would drop a pause silently. *)
              if not (is_comment cmd) then
                List.iter (fun (x, sch) ->
                  if not sch && may_yield x
                     && not (contains cmd ("return run function mcaml:" ^ x))
                  then failwith
                      (Printf.sprintf "yield_unwind: unsupported call form \
                                       to yielding function %s in %s: %s"
                         x n cmd)) (refs cmd)) arr;
        let sites = Array.of_list (List.rev !sites) in
        let nsites = Array.length sites in
        let seg_name j = Printf.sprintf "%s__s%d" n j in
        (* Does anything follow site j (non-comment)? *)
        let rest_nonempty j =
          let r = ref false in
          for i = sites.(j) + 1 to len - 1 do
            if not (is_comment arr.(i)) then r := true
          done;
          !r
        in
        let rewritten = Array.copy arr in
        Array.iteri (fun j i ->
          match parse_call arr.(i) with
          | None -> assert false
          | Some (guards, x, with_tail) ->
              let x =
                if with_tail = "" then x
                else begin
                  incr nwrap;
                  let w = Printf.sprintf "%s__w%d" n !nwrap in
                  extra := (w, [ Printf.sprintf "return run function mcaml:%s%s"
                                   x with_tail ]) :: !extra;
                  w
                end
              in
              let action =
                if is_helper n then "return 1"   (* transparent: caller records *)
                else begin
                  let prefix = if is_helper x then helper_rest x else [] in
                  let seg = if rest_nonempty j then Some (seg_name j) else None in
                  match prefix, seg with
                  | [], None -> "return 1"
                  | [], Some s -> record_cmd s
                  | p, s ->
                      let k = Printf.sprintf "%s__k%d" n j in
                      extra := (k, p @ (match s with
                                        | Some s -> [ "return run function mcaml:" ^ s ]
                                        | None -> [])) :: !extra;
                      record_cmd k
                end
              in
              let g = if guards = "" then "" else guards ^ " " in
              rewritten.(i) <-
                Printf.sprintf "execute %sif function mcaml:%s run %s" g x action)
          sites;
        (* Segments: lines after site j up to and including site j+1,
           then hand off; the last runs to the end. *)
        if not (is_helper n) then
          Array.iteri (fun j i ->
            if rest_nonempty j then begin
              let stop = if j + 1 < nsites then sites.(j + 1) else len - 1 in
              let body = Array.to_list (Array.sub rewritten (i + 1) (stop - i)) in
              let handoff =
                if j + 1 < nsites && rest_nonempty (j + 1)
                then [ "return run function mcaml:" ^ seg_name (j + 1) ]
                else []
              in
              extra := (seg_name j, body @ handoff) :: !extra
            end) sites;
        (* Chain, not copy: F itself stops after its first site and
           hands off to that site's segment, so every line after it
           exists once (in its segment) instead of twice. The normal
           path pays one handoff per site passed; measured +0.12%
           commands at most on the heavy canary suites. *)
        let main =
          if is_helper n || nsites = 0 || not (rest_nonempty 0) then
            Array.to_list rewritten
          else
            Array.to_list (Array.sub rewritten 0 (sites.(0) + 1))
            @ [ "return run function mcaml:" ^ seg_name 0 ]
        in
        (n, main)
      end) files
    in
    guard_entries ~public_entries (out @ List.rev !extra)
  end

(* Layout: [<parent>__s<N>] / [__k<N>] / [__w<N>] → [<parent>/s<N>] … *)
let private_suffix (n : string) : (string * string) option =
  let try_tag tag =
    let needle = "__" ^ tag in
    let ln = String.length needle in
    let rec scan i =
      if i < 0 then None
      else if String.sub n i ln = needle
           && is_digits (String.sub n (i + ln) (String.length n - i - ln))
      then Some (String.sub n 0 i, tag ^ String.sub n (i + ln) (String.length n - i - ln))
      else scan (i - 1)
    in
    if String.length n <= ln then None else scan (String.length n - ln)
  in
  List.fold_left (fun acc t -> match acc with Some _ -> acc | None -> try_tag t)
    None [ "s"; "k"; "w"; "e" ]
