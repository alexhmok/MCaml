(* yield_unwind.ml — the tick scheduler (default; MCAML_YIELD_UNWIND=0
   keeps the legacy tick_guard): budget checkpoints that may pause at ANY call depth, by unwinding the whole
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

   Limits: a scheduled resume runs as the server, so code using
   `@s`/`~` from a `cmd!` loses its executor across a pause; one task at
   a time ([U]/[R] are global). *)

(* On by default; MCAML_YIELD_UNWIND=0 keeps the legacy tick_guard (a
   per-loop counter whose yield returns one level) for A/B. *)
let enabled () = Sys.getenv_opt "MCAML_YIELD_UNWIND" <> Some "0"

let starts_with ~prefix s =
  let lp = String.length prefix in
  String.length s >= lp && String.sub s 0 lp = prefix

let ends_with ~suffix s =
  let ls = String.length suffix and n = String.length s in
  n >= ls && String.sub s (n - ls) ls = suffix

let is_digits s =
  s <> "" && String.for_all (fun c -> c >= '0' && c <= '9') s

(* Command-text helpers and vanilla-calibrated pricing: shared with
   tick_split, see cost.ml. *)
let find_from = Cost.find_from
let contains = Cost.contains
let fn_prefix = Cost.fn_prefix
let is_name_char = Cost.is_name_char
let refs = Cost.refs
let cmd_cost = Cost.cmd_cost
let cost_table = Cost.cost_table

(* ---- runtime names ---- *)

let budget = "$budget"
let budget_tick = "$budget_tick"
let budget_now = "$budget_now"
let budget_fresh = "$budget_fresh"
let sched = "mcaml:sched"
let resume = "__resume"
let busy = "$busy"
let busy_file = "__busy"
let runtime_names =
  [ "__budget_out"; "__budget_refill"; "__budget_consume"; resume;
    "__resume_merge";
    "__resume_run"; "__resume_call0"; "__resume_call"; "__resume_later";
    busy_file ]

(* Files that never pause. The string helpers' loops take their price off
   $budget like a checkpoint, but go on whatever is left. *)
let never_yields n =
  List.mem n runtime_names || starts_with ~prefix:"__str_" n

let yield_file t = t ^ "__yield"

(* A failed assertion (assertion.ml) ends in [fail_file]. *)
let fail_file = "__fail"
let abort_file = "__abort"

(* Every record carries [c], what its continuation costs; the
   dispatcher charges it (plus its own per-record overhead) to $budget
   before running it, and checks the budget before taking the next
   record — unwinding a deep stack used to resume every record in one
   uncharged chain. A loop or chunk record has c:0: its target starts
   with a checkpoint that charges itself. *)
let record_cmd ?(cost = 0) k =
  Printf.sprintf
    "return run data modify storage %s U append value {k:\"%s\",c:%d}"
    sched k cost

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
  let refill_lines =
    [ Printf.sprintf "scoreboard players operation %s vars = %s vars"
        budget_tick budget_now;
      Printf.sprintf "scoreboard players set %s vars %d" budget n ]
  in
  let restore =
    List.init nparams (fun i ->
      Printf.sprintf
        "execute if data storage %s cur.p%d store result score param_%d \
         vars run data get storage %s cur.p%d" sched i i sched i)
  in
  let merge_lines =
    [ Printf.sprintf
        "execute unless data storage %s R run data modify storage %s R \
         set value []" sched sched;
      Printf.sprintf "execute unless data storage %s U[0] run return 0"
        sched;
      Printf.sprintf
        "data modify storage %s R append from storage %s U[-1]" sched sched;
      Printf.sprintf "data remove storage %s U[-1]" sched;
      "return run function mcaml:__resume_merge" ]
  in
  let run_tail =
    [ Printf.sprintf
        "data modify storage %s cur set from storage %s R[-1]" sched sched;
      Printf.sprintf "data remove storage %s R[-1]" sched ]
    @ restore
    @ [ "execute if function mcaml:__resume_call0 run return 1";
        "return run function mcaml:__resume_run" ]
  in
  let call0_lines =
    [ Printf.sprintf
        "return run function mcaml:__resume_call with storage %s cur" sched ]
  in
  let call_lines =
    [ Printf.sprintf "$scoreboard players remove %s vars $(c)" budget;
      "$return run function mcaml:$(k)" ]
  in
  (* Per record: one merge step, one run step (its two head lines, this
     charge line and [run_tail]), call0 and call. *)
  let overhead =
    List.fold_left (fun a l -> a + cmd_cost l) 0
      (merge_lines @ run_tail @ call0_lines @ call_lines)
    + 2 + 1 + 1
  in
  [ ("__budget_out",
     [ Printf.sprintf
         "execute store result score %s vars run time query gametime"
         budget_now;
       Printf.sprintf
         "execute unless score %s vars = %s vars run return run function \
          mcaml:__budget_refill" budget_now budget_tick;
       (* Progress: the first unit to run out after __resume refilled
          (whose dispatch overhead may have eaten the budget) still runs
          once, so every tick makes progress whatever the budget. *)
       Printf.sprintf
         "execute if score %s vars matches 1 run return run function \
          mcaml:__budget_consume" budget_fresh;
       "return 1" ]);
    ("__budget_refill", refill_lines @
     [ (* a refill itself lets its unit run *)
       Printf.sprintf "scoreboard players set %s vars 0" budget_fresh ]);
    ("__budget_consume",
     [ Printf.sprintf "scoreboard players set %s vars 0" budget_fresh ]);
    (resume,
     [ (* Nothing else runs inside this chain: entry points called by
          the resumed code (none are, but a loop entry re-enters its own
          file) must pass the busy guard. A yield sets it again. *)
       Printf.sprintf "scoreboard players set %s vars 0" busy;
       (* A scheduled function always starts a new chain: refill here,
          and hand the first unit that runs out the progress token. *)
       Printf.sprintf
         "execute store result score %s vars run time query gametime"
         budget_now ]
     @ refill_lines
     @ [ Printf.sprintf "scoreboard players set %s vars 1" budget_fresh;
       "function mcaml:__resume_merge";
       "execute if function mcaml:__resume_run run return 0" ]
     @ release_cmds);
    ("__resume_merge", merge_lines);
    ("__resume_run",
     [ Printf.sprintf "execute unless data storage %s R[0] run return fail"
         sched;
       (* Budget spent: leave the rest of the stack for the next tick. *)
       Printf.sprintf
         "execute if score %s vars matches ..0 if function \
          mcaml:__budget_out run return run function mcaml:__resume_later"
         budget;
       (* This record's dispatch: merge + run + call, priced like code. *)
       Printf.sprintf "scoreboard players remove %s vars %d" budget overhead ]
     @ run_tail);
    ("__resume_call0", call0_lines);
    ("__resume_call", call_lines);
    ("__resume_later",
     [ Printf.sprintf "scoreboard players set %s vars 1" busy;
       Printf.sprintf "schedule function mcaml:%s 1t" resume;
       "return 1" ]) ]

(* Added by [guard_entries], after 4a's sweep (nothing calls it before
   the guards exist). *)
let busy_file_cmds =
  [ "tellraw @a {\"text\":\"[MCaml] busy: a paused run has not \
     finished yet; try again when $busy is 0\",\"color\":\"red\"}";
    "return fail" ]

(* A failed assertion stops the run: [fail_file] returns 1, which every
   caller up to the entry point (or [__resume_run]) passes on as it does
   for a yield. The records and frames that leaves behind cannot be
   dropped before the unwinding is over, so [abort_file] does it on the
   next tick; until then [$busy] keeps entry points out. *)
let abort_files ~heap =
  [ (fail_file,
     [ Printf.sprintf "scoreboard players set %s vars 1" busy;
       "scoreboard players reset $ret vars";
       Printf.sprintf "schedule function mcaml:%s 1t" abort_file;
       "return 1" ]);
    (abort_file,
     [ Printf.sprintf "data modify storage %s U set value []" sched;
       Printf.sprintf "data modify storage %s R set value []" sched;
       "data modify storage mcaml:stk frames set value []" ]
     @ heap @ release_cmds
     @ [ Printf.sprintf "scoreboard players set %s vars 0" budget_fresh;
         Printf.sprintf "scoreboard players set %s vars 0" busy ]) ]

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

(* Step 6 knobs. A loop whose iteration costs at most [tight_iter] is
   chained through K copies of itself so its checkpoint runs once per K
   iterations: K is the largest value <= MCAML_YIELD_K (default 4; 1
   disables) with K x iteration <= the per-unit cap (budget / 20).
   Measured on mc_test_suite (the canary's tight-loop suite), commands vs
   lines against the scheduler off: K=1 +0.2% / +5.9%, K=2 -8.1% /
   +13.3%, K=4 -12.2% / +28.0%, K=8 -14.2% / +57.4%; other suites gain
   under 1%. *)
let max_k () =
  match int_of_string_opt (Option.value ~default:"" (Sys.getenv_opt "MCAML_YIELD_K")) with
  | Some k when k >= 1 -> k
  | _ -> 4

let tight_iter = 64

let unit_cap () = max 1 (Tick_guard.tick_commands () / 20)

(* The slow path lets a unit run without paying in two cases: a new
   tick's refill overwrites $budget (the asking unit's charge included),
   and after a resume the progress token lets the first unit that runs
   out go ahead, however late in the tick. Either way the tick runs its
   whole budget plus one free unit: harmless for a small unit, but a
   18,000-command loop body or a 50,000-command chunk then overran the
   chain limit. So a unit above [unit_cap] takes its slow path through
   [<t>__b0], which
     - refuses the token unless the tick has done next to nothing yet
       ([head_start]: the dispatch of this very unit). The unit then
       yields and is the first record of the next tick, so it still
       makes progress;
     - charges the unit after a refill ($budget is positive only then).
   Nothing changes on the normal path. *)
let head_start () = unit_cap () + 500

let charged_file target = target ^ "__b0"

let charged_files ~target ~cost =
  if cost <= unit_cap () then []
  else
    let spent = Tick_guard.tick_commands () - head_start () - cost - 1 in
    [ (charged_file target,
       [ "execute if function mcaml:__budget_out run return 1";
         Printf.sprintf "execute if score %s vars matches ..%d run return 1"
           budget spent;
         Printf.sprintf
           "execute if score %s vars matches 1.. run scoreboard players \
            remove %s vars %d" budget budget cost ]) ]

let checkpoint_cmds ~target ~cost =
  [ checkpoint_prefix ^ string_of_int cost;
    Printf.sprintf
      "execute if score %s vars matches ..0 if function mcaml:%s \
       run return run function mcaml:%s" budget
      (if cost > unit_cap () then charged_file target else "__budget_out")
      (yield_file target) ]

let yield_cmds ~target ~params =
  [ Printf.sprintf
      "execute unless data storage %s U run data modify storage %s U set \
       value []" sched sched;
    Printf.sprintf "data modify storage %s U append value {k:\"%s\",c:0}"
      sched target ]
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

(* The tick_split heads (functions that were cut) and chunks of [files]. *)
let cut_heads (files : (string * string list) list) : (string, unit) Hashtbl.t =
  let heads = Hashtbl.create 16 in
  List.iter (fun (_, c) ->
    List.iter (fun l ->
      match cut_target l with
      | Some t ->
          (match find_from t "__cont" 0 with
           | Some j -> Hashtbl.replace heads (String.sub t 0 j) ()
           | None -> ())
      | None -> ()) c) files;
  heads

let is_chunk heads n =
  match find_from n "__cont" 0 with
  | Some j -> is_digits (String.sub n (j + 6) (String.length n - j - 6))
              && Hashtbl.mem heads (String.sub n 0 j)
  | None -> false

let cut_checkpoints ~(loop_entries : string list) ~(cost : string -> int)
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
    let cost = cost target in
    yields := charged_files ~target ~cost
              @ (yield_file target,
                 yield_cmds ~target ~params:(family_params target))
              :: !yields;
    checkpoint_cmds ~target ~cost
  in
  let heads = cut_heads files in
  (* Every chunk starts with its own checkpoint (so a chunk resumed on a
     later tick charges that tick), and a cut is a plain tail call. *)
  let chunk = is_chunk heads in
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

(* Replace every exact reference to file [a] — `function mcaml:a` tokens
   and `{k:"a"}` records — by [b]. *)
let rename_refs ~a ~b (cmd : string) : string =
  let buf = Buffer.create (String.length cmd + 8) in
  (* A record is {k:"NAME",c:N}: match up to the closing quote. *)
  let tok = fn_prefix ^ a and rec_ = "{k:\"" ^ a ^ "\"" in
  let lt = String.length tok and lr = String.length rec_ in
  let n = String.length cmd in
  let i = ref 0 in
  while !i < n do
    if !i + lt <= n && String.sub cmd !i lt = tok
       && (!i + lt = n || not (is_name_char cmd.[!i + lt])) then begin
      Buffer.add_string buf (fn_prefix ^ b); i := !i + lt
    end else if !i + lr <= n && String.sub cmd !i lr = rec_ then begin
      Buffer.add_string buf ("{k:\"" ^ b ^ "\""); i := !i + lr
    end else begin
      Buffer.add_char buf cmd.[!i]; incr i
    end
  done;
  Buffer.contents buf

(* The function a helper file belongs to: [f_call3], [f__arm2],
   [f__body] all belong to [f]'s unit for charging purposes. *)
let rec owner (n : string) : string =
  let strip_suffix tag =
    match find_from n tag 0 with
    | None -> None
    | Some _ ->
        let rec last i acc =
          match find_from n tag i with
          | Some j -> last (j + 1) (Some j)
          | None -> acc
        in
        (match last 0 None with
         | Some j when is_digits (String.sub n (j + String.length tag)
                                    (String.length n - j - String.length tag)) ->
             Some (String.sub n 0 j)
         | _ -> None)
  in
  match strip_suffix "_call" with
  | Some o -> owner o
  | None ->
      (match strip_suffix "__arm" with
       | Some o -> owner o
       | None -> n)


let static_loops_disabled () =
  Sys.getenv_opt "MCAML_NO_STATIC_LOOPS" = Some "1"

let checkpoints ?(static_trips : (string * int) list = [])
    ~(guarded : (string * int) list)
    (files : (string * string list) list) : (string * string list) list =
  if Tick_guard.disabled () then files
  else
    let legacy = Tick_guard.legacy_iter_limit_override () <> None in
    let tbl = Hashtbl.create 256 in
    List.iter (fun (n, c) -> Hashtbl.replace tbl n c) files;
    let heads = cut_heads files in
    let target_of f = Tick_guard.entry_file_name files f in
    let all_entries = List.map (fun (f, _) -> target_of f) guarded in
    let ck_cost =
      List.fold_left (fun a l -> a + cmd_cost l) 0
        (checkpoint_cmds ~target:"x" ~cost:0) in
    (* Price every checkpointed unit (a loop iteration, a recursive
       activation, a chunk) from its emitted lines at vanilla's chain
       cost, callees included up to the next file that charges itself
       (a skipped constant-trip loop counts its trip count times); the
       CFG estimate [body_cost] is a floor. *)
    let pricer ~skip =
      let trip = Hashtbl.create 16 in
      List.iter (fun (f, t) ->
        if Hashtbl.mem skip (target_of f) then begin
          Hashtbl.replace trip (target_of f) t;
          (* the wrapper (LICM preheader) runs once; the body T times *)
        end) static_trips;
      let stop g =
        (List.mem g all_entries && not (Hashtbl.mem skip g))
        || Hashtbl.mem heads g || is_chunk heads g in
      let mult g = match Hashtbl.find_opt trip g with Some t -> t | None -> 1 in
      let price = cost_table ~mult tbl ~stop in
      (fun t -> match Hashtbl.find_opt tbl t with
                | Some c -> price c | None -> 0), stop
    in
    (* Step 5: a loop whose trip count T is a compile-time constant needs
       no checkpoint of its own when T x one iteration fits the per-unit
       cap AND every file that calls it belongs to a unit that charges
       itself (a checkpointed loop or recursion, a chunk, or another
       such loop): that unit's price then includes the whole loop.
       Iterated to a fixed point for nested constant loops. *)
    let skip = Hashtbl.create 16 in
    if not (static_loops_disabled ()) && not legacy then begin
      let changed = ref true in
      while !changed do
        changed := false;
        let file_cost, stop = pricer ~skip in
        (* [covered x]: the code of file [x] runs inside a unit that
           charges itself: x's own unit does, or every caller of that
           unit is covered (it is priced into its callers' units
           through the call graph). An entry point has no callers. *)
        let callers_of o =
          List.filter_map (fun (n, c) ->
            if owner n = o then None
            else if List.exists (fun l ->
                      List.exists (fun (x, sch) -> not sch && owner x = o)
                        (refs l)) c
            then Some n else None) files
        in
        let memo = Hashtbl.create 32 in
        let rec covered x =
          let o = owner x in
          match Hashtbl.find_opt memo o with
          | Some v -> v
          | None ->
              Hashtbl.replace memo o false;        (* cycle: not covered *)
              let ot = if Hashtbl.mem tbl o then target_of o else o in
              let v =
                stop o || stop ot || Hashtbl.mem skip ot || Hashtbl.mem skip o
                || (let cs = callers_of o in
                    cs <> [] && List.for_all covered cs)
              in
              Hashtbl.replace memo o v;
              v
        in
        let charged_owner = covered in
        List.iter (fun (f, t) ->
          let tg = target_of f in
          if not (Hashtbl.mem skip tg) && not (Hashtbl.mem heads tg)
             && t * (file_cost tg + ck_cost) <= unit_cap () then begin
            let callers =
              List.filter_map (fun (n, c) ->
                if n = tg || n = f || owner n = f then None
                else if List.exists (fun l ->
                          List.exists (fun (x, sch) -> not sch && x = f)
                            (refs l)) c
                then Some n else None) files
            in
            if callers <> [] && List.for_all charged_owner callers then begin
              Hashtbl.replace skip tg ();
              changed := true
            end
          end) static_trips
      done
    end;
    let file_cost, _ = pricer ~skip in
    let file_price t = ck_cost + file_cost t in
    let loop_entries = List.filter (fun t -> not (Hashtbl.mem skip t)) all_entries in
    let files, cut_ys = cut_checkpoints ~loop_entries ~cost:file_price files in
    let copies = ref [] in
    let files, ys =
      List.fold_left (fun (acc, ys) (fname, body_cost) ->
        let target = Tick_guard.entry_file_name acc fname in
        if Hashtbl.mem skip target then (acc, ys)
        else begin
          let iter =
            if legacy then iter_cost ~body_cost
            else max (iter_cost ~body_cost) (file_price target)
          in
          (* Step 6: K chained copies for a tight loop. *)
          (* Only a real loop (its file tail-calls itself); a recursive
             activation's copies would never run, yet be charged. *)
          let self_loop =
            List.exists (fun l -> rename_refs ~a:target ~b:"\000" l <> l)
              (try List.assoc target acc with Not_found -> [])
          in
          let k =
            if legacy || not self_loop || Hashtbl.mem heads target
               || iter > tight_iter then 1
            else max 1 (min (max_k ()) (unit_cap () / iter))
          in
          let acc =
            if k < 2 then acc
            else begin
              let name i = if i = 0 then target
                else Printf.sprintf "%s__u%d" target i in
              let orig = List.assoc target acc in
              let chain i = List.map (rename_refs ~a:target ~b:(name ((i + 1) mod k))) orig in
              for i = 1 to k - 1 do copies := (name i, chain i) :: !copies done;
              List.map (fun (n, c) -> if n = target then (n, chain 0) else (n, c)) acc
            end
          in
          let cmds = checkpoint_cmds ~target ~cost:(k * iter) in
          let params =
            params_of (try List.assoc target acc with Not_found -> []) in
          (List.map (fun (n, c) -> if n = target then (n, cmds @ c) else (n, c))
             acc,
           charged_files ~target ~cost:(k * iter)
           @ (yield_file target, yield_cmds ~target ~params) :: ys)
        end)
        (files, cut_ys) guarded
    in
    let ys = List.rev_append !copies ys in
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
    let any_ck = List.exists (fun (n, _) -> ends_with ~suffix:"__yield" n) ys in
    files @ List.rev ys @ (if any_ck then runtime_files ~nparams else [])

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
      (* __globals_init starts `__main` like a player would. *)
      let outside n = n = "__globals_init" in
      let referenced =
        List.exists (fun (n, c) ->
          not (outside n) && List.exists (fun l -> rename_refs ~a:e ~b:"\000" l <> l) c) files
      in
      if not referenced then
        List.map (fun (n, c) -> if n = e then (n, busy_guard :: c) else (n, c))
          files
      else
        let inner = e ^ "__e0" in
        List.concat_map (fun (n, c) ->
          let c =
            if outside n then c else List.map (rename_refs ~a:e ~b:inner) c in
          if n = e then
            [ (e, [ busy_guard; "return run function mcaml:" ^ inner ]);
              (inner, c) ]
          else [ (n, c) ]) files) files public_entries

let rewrite ~(public_targets : string list) ?(public_entries = [])
    (files : (string * string list) list) : (string * string list) list =
  let tbl : (string, string list) Hashtbl.t = Hashtbl.create 256 in
  List.iter (fun (n, c) -> Hashtbl.replace tbl n c) files;
  (* The runtime itself (the dispatcher charges $budget too) is never
     rewritten. *)
  let seeds =
    List.filter_map (fun (n, c) ->
      if not (never_yields n)
         && List.exists (starts_with ~prefix:checkpoint_prefix) c then Some n
      else None) files
  in
  let failing = List.mem_assoc fail_file files in
  if seeds = [] && not failing then files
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
    let close set =
      let changed = ref true in
      while !changed do
        changed := false;
        List.iter (fun (n, xs) ->
          if not (Hashtbl.mem set n) && not (never_yields n)
             && List.exists (Hashtbl.mem set) xs then begin
            Hashtbl.replace set n ();
            changed := true
          end) edges
      done in
    close may;
    let may_yield n = Hashtbl.mem may n in
    (* The files a failed assertion can unwind through. A call to one that
       cannot pause needs no continuation: it only passes the 1 on. *)
    let fails : (string, unit) Hashtbl.t = Hashtbl.create 64 in
    if failing then Hashtbl.replace fails fail_file ();
    close fails;
    let only_fails n = Hashtbl.mem fails n && not (may_yield n) in
    let price = cost_table tbl ~stop:may_yield in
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
    let pass_on cmd =
      match parse_call cmd with
      | Some (guards, x, tail) when only_fails x ->
          let g = if guards = "" then "" else guards ^ " " in
          if tail = "" then
            Printf.sprintf "execute %sif function mcaml:%s run return 1" g x
          else
            (* `if function` takes no `with`. *)
            let w = x ^ "__w0" in
            if not (List.mem_assoc w !extra) then
              extra := (w, [ Printf.sprintf "return run function mcaml:%s%s"
                               x tail ]) :: !extra;
            Printf.sprintf "execute %sif function mcaml:%s run return 1" g w
      | _ -> cmd in
    let out = List.map (fun (n, _) ->
      let c = Hashtbl.find tbl_tail n in
      let c = if failing then List.map pass_on c else c in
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
                  (* Segment j: the lines after site j up to the next
                     site, priced like a checkpoint's unit (callees that
                     may pause charge themselves). *)
                  let seg_cost =
                    let stop = if j + 1 < nsites then sites.(j + 1) else len - 1 in
                    price (Array.to_list (Array.sub arr (i + 1) (stop - i)))
                  in
                  let cost = seg_cost + price prefix + 2 in
                  match prefix, seg with
                  | [], None -> "return 1"
                  | [], Some s -> record_cmd ~cost s
                  | p, s ->
                      let k = Printf.sprintf "%s__k%d" n j in
                      extra := (k, p @ (match s with
                                        | Some s -> [ "return run function mcaml:" ^ s ]
                                        | None -> [])) :: !extra;
                      record_cmd ~cost k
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
    None [ "s"; "k"; "w"; "e"; "u"; "b" ]
