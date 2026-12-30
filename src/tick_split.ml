(* tick_split.ml — straight-line split-point insertion (plan §1.4).

   Post-pass over the flat [(filename, commands) list] that
   [Codegen_cfg.emit] produces. Walks each main-body file and, when its
   chain cost exceeds [MCAML_TICK_BUDGET] (default: 50000/65536
   of the chain limit, [Cost.chain_limit]), cuts the
   file into a chain of continuation files linked by
   [schedule function mcaml:<name>__cont<N> 1t]. Helper files
   ([<fname>_call<N>], [<aid>_get]) are left strictly alone: the §1.5
   safety argument says their bodies must execute as one atomic unit
   because a split inside a save/restore helper would unbalance
   [storage mcaml:stk frames].

   Continuation files are *not* wrapped in save/restore — they are
   resumptions of the original function's execution, not fresh calls,
   so scoreboards and [storage mcaml:heap]/[storage mcaml:stk] all
   carry state across the split automatically.

   Loop-aware splitting (per-iteration budget guarding for TCO'd
   self-loops; plan §1.6) is a follow-up session; this file handles
   only straight-line overflow. *)

(* 50000 at the default chain limit (Cost.chain_limit). *)
let default_budget () = max 2 (Cost.share_of_chain_limit 50000)

let budget () : int =
  try
    let s = Sys.getenv "MCAML_TICK_BUDGET" in
    let n = int_of_string s in
    if n < 2 then 2 else n
  with Not_found | Failure _ -> default_budget ()

(* Name-based helper detection. Mirrors the naming convention of every
   atomic helper file [Codegen_cfg]/[Codegen_helpers] generate. A user
   function whose name happens to collide with one of these shapes
   will also be skipped; that is an accepted false-positive — the cost
   is only that it won't be split.

   This list must stay in sync with every helper-file name minted
   below main.ml's Phase 3/[codegen_cfg.ml]:
     - [<fname>_call<N>]                    non-tail-call save/restore
     - [<aid>_get] / [<aid>_set]             array/pool macro getter/setter
                                              (also covers [scratch_get],
                                              [permheap_get], etc. — any
                                              pool name, not just per-aid)
     - [cons_head] / [cons_tail]             cons-cell macro getters
     - [obj_tag] / [obj_f<k>]                ADT/tuple/record macro getters
     - [obj_cell]                           copy of a heap cell
     - [apply] / [apply_jump] / [apply_dispatch_<code>]     F5 closure apply-dispatch chain
     - [region_truncate_<k>_scratch]
       / [region_truncate_<k>_objpool]       region-exit bump-counter restore
     - [region_walker_list_stash]
       / [region_walker_list_rebuild]        region-exit list deep-copy walker
     - [<fname>__arm<N>]                     outlined if-arm (MCAML_OUTLINE_ARMS):
                                              its caller resumes on the next line
                                              as soon as the arm returns, so a
                                              scheduled continuation inside the
                                              arm would run AFTER the caller's
                                              later lines

   Every one of these self-recurses or dispatches via a plain
   synchronous [function mcaml:...] call and its caller depends on the
   WHOLE body completing before reading a result or proceeding past a
   region exit — splitting mid-body would silently desynchronize the
   caller from a still-in-flight dispatch/walk (confirmed: under a
   tuned-down MCAML_TICK_BUDGET, [apply.mcfunction] and the region
   walker helpers used to get split exactly this way, since only the
   [_call<N>]/[_get] shapes were excluded here). *)
let has_suffix (s : string) (suf : string) : bool =
  String.ends_with ~suffix:suf s

let has_prefix (s : string) (pre : string) : bool =
  String.starts_with ~prefix:pre s

let is_call_helper (name : string) : bool =
  let n = String.length name in
  let j = ref n in
  while !j > 0 &&
        (let c = name.[!j - 1] in c >= '0' && c <= '9')
  do decr j done;
  !j < n && !j >= 5 && String.sub name (!j - 5) 5 = "_call"

(* [obj_f<k>] / [apply_dispatch_<code>]: fixed prefix, all-digit tail. *)
let is_prefix_then_digits (name : string) (pre : string) : bool =
  has_prefix name pre &&
  (let n = String.length name and p = String.length pre in
   n > p &&
   let rec all_digits i = i >= n || (name.[i] >= '0' && name.[i] <= '9' && all_digits (i + 1)) in
   all_digits p)

(* [<fname>__arm<N>]: outlined if-arm file (codegen_cfg's outline_arms). *)
let is_arm_file (name : string) : bool =
  let n = String.length name in
  let j = ref n in
  while !j > 0 &&
        (let c = name.[!j - 1] in c >= '0' && c <= '9')
  do decr j done;
  !j < n && !j >= 5 && String.sub name (!j - 5) 5 = "__arm"

let is_helper_file (name : string) : bool =
  has_suffix name "_get" || has_suffix name "_set"
  || is_call_helper name
  || is_arm_file name
  || is_prefix_then_digits name "obj_f"
  || is_prefix_then_digits name "apply_dispatch_"
  || has_prefix name "region_truncate_"
  || (match name with
      | "apply" | "apply_jump" | "obj_cell" | "cons_head" | "cons_tail" | "obj_tag"
      | "region_walker_list_stash" | "region_walker_list_rebuild" -> true
      | _ -> false)

(* `#` lines (MCAML_DEBUG_INFO source markers) are dropped by vanilla at
   load: they don't count against the budget, so a debug build splits at
   exactly the same commands as a default build. *)
let is_comment (c : string) : bool = String.length c > 0 && c.[0] = '#'

(* Weighted splitting. A command's weight is what it can charge against
   the chain limit this tick: vanilla's cost of the line plus that of the
   functions it calls ([weigh_chain]). Counting lines instead let a
   guard-heavy file, or one making many calls, run past the limit
   uncut, and vanilla then drops the rest of the chain.

   Cutting around a call is safe only because the scheduler
   (yield_unwind) turns a cut into a checkpoint that pauses every caller
   and lets no other entry point in meanwhile. The legacy tick_guard cut
   returns to the caller at once, so MCAML_YIELD_UNWIND=0 keeps the
   historical one-per-line weights ([weigh_lines]) and its exact output;
   MCAML_SPLIT_BY_LINES=1 selects them with the scheduler on (A/B). *)
let by_lines () =
  not (Yield_unwind.enabled ())
  || Sys.getenv_opt "MCAML_SPLIT_BY_LINES" = Some "1"

type weigh = string -> int

(* Take a head of [xs] whose command weights sum to at most [cap] (but
   at least one command, so a chain always makes progress), returning
   ([head], [tail]). A comment goes with the head when the command after
   it also fits — so a source marker never ends up separated from the
   command it marks. *)
let split_at ~(weigh : weigh) (cap : int) (xs : string list)
    : string list * string list =
  let rec next_weight = function
    | x :: rest when is_comment x -> next_weight rest
    | x :: _ -> Some (weigh x)
    | [] -> None
  in
  let rec go used took acc = function
    | x :: rest when is_comment x ->
        let fits = match next_weight rest with
          | None -> used < cap
          | Some w -> used + w <= cap || not took in
        if fits then go used took (x :: acc) rest
        else (List.rev acc, x :: rest)
    | [] -> (List.rev acc, [])
    | x :: rest ->
        let w = weigh x in
        if used + w <= cap || not took then go (used + w) true (x :: acc) rest
        else (List.rev acc, x :: rest)
  in
  go 0 false [] xs

(* Call staging: a line that loads a call's arguments into the shared
   transfer slots (param_N, the apply-dispatch [$apply_arg_*] bank, the
   [mcaml:tmp args] macro arguments). The call that reads them must run
   in the same tick: a continuation scheduled in between resumes on a
   later tick, after any other function may have overwritten those
   slots. 3b call windows inline more calls into their caller (a
   frameless call is params + `function` in the caller's own file), so
   [keep_staging_with_call] moves a cut that would land right after
   staging lines to before them. Gated with the windows
   (MCAML_NO_CALL_WINDOWS=1 keeps the historical cuts). *)
let contains (s : string) (sub : string) : bool =
  let n = String.length s and m = String.length sub in
  let rec go i = i + m <= n && (String.sub s i m = sub || go (i + 1)) in
  go 0

let is_call_staging (c : string) : bool =
  contains c "players operation param_" || contains c "players set param_"
  || contains c "players operation $apply_arg_"
  || contains c "storage mcaml:tmp args"

let keep_staging_with_call ((head, tail) : string list * string list)
    : string list * string list =
  if tail = [] || Call_windows.disabled () then (head, tail)
  else begin
    (* Peel trailing staging lines (and the markers among them). *)
    let rec peel moved = function
      | c :: rest when is_comment c || is_call_staging c -> peel (c :: moved) rest
      | rest -> (rest, moved)
    in
    let kept_rev, moved = peel [] (List.rev head) in
    let has_cmd = List.exists (fun c -> not (is_comment c)) kept_rev in
    if moved = [] || not has_cmd
       || List.for_all is_comment moved then (head, tail)
    else (List.rev kept_rev, moved @ tail)
  end

(* Split one main-body file's command list into a chain. [orig] is the
   user-visible function name (the name the original file carried); the
   first chunk keeps that name so external callers continue to hit it,
   and subsequent chunks are named [<orig>__cont<N>].

   The cut point is one command before the budget so the trailing
   [schedule function] line keeps the emitted-chunk size at (head+1)
   commands, still within budget. *)
let split_one ~(weigh : weigh) ~(budget : int) (orig : string)
    (cmds : string list) : (string * string list) list =
  let rec go cont_index cmds =
    let name =
      if cont_index = 0 then orig
      else Printf.sprintf "%s__cont%d" orig cont_index
    in
    (* Count without scanning twice: we already need to know whether
       [List.length cmds > budget], so do it once with a bounded scan. *)
    let rec exceeds n = function
      | c :: rest when is_comment c -> exceeds n rest
      | c :: rest -> let n = n - weigh c in n < 0 || exceeds n rest
      | [] -> false
    in
    if not (exceeds budget cmds) then [(name, cmds)]
    else begin
      let head_count = budget - 1 in
      let head, tail =
        keep_staging_with_call (split_at ~weigh head_count cmds) in
      let next_name = Printf.sprintf "%s__cont%d" orig (cont_index + 1) in
      let sched =
        Printf.sprintf "schedule function mcaml:%s 1t" next_name
      in
      (name, head @ [sched]) :: go (cont_index + 1) tail
    end
  in
  go 0 cmds

(* The arm file a command dispatches to, if any: a line ending in
   `function mcaml:<fname>__arm<N>` (possibly behind an `execute` guard). *)
let arm_target (c : string) : string option =
  let key = "function mcaml:" in
  let k = String.length key and n = String.length c in
  let rec last i =
    if i < 0 then None
    else if String.sub c i k = key then Some (i + k)
    else last (i - 1) in
  match last (n - k) with
  | Some start ->
      let t = String.sub c start (n - start) in
      if is_arm_file t && not (String.contains t ' ') then Some t else None
  | None -> None

(* The historical weights: one per line, plus an arm dispatch's arm.
   Arm dispatches form a tree (each arm file is minted once, under one
   parent), so no cycles. *)
let weigh_lines table : weigh =
  let memo = Hashtbl.create 64 in
  let rec weigh c =
    match arm_target c with
    | Some t when Hashtbl.mem table t -> 1 + file_weight t
    | _ -> 1
  and file_weight t =
    match Hashtbl.find_opt memo t with
    | Some w -> w
    | None ->
        let w = List.fold_left (fun acc c ->
          if is_comment c then acc else acc + weigh c) 0
          (Hashtbl.find table t) in
        Hashtbl.add memo t w;
        w
  in
  weigh

(* Vanilla's chain cost, the lines of every function the command calls
   included — except a file that this pass cuts itself: its chunks start
   with checkpoints and charge themselves. A call back into a file being
   priced, or into [self] (the file being cut: a loop's back-edge),
   costs its invocation only. *)
let weigh_chain ~(budget : int) table : self:string -> weigh =
  let memo = Hashtbl.create 64 and active = Hashtbl.create 16 in
  let rec weigh c =
    List.fold_left (fun acc (g, scheduled) ->
      if scheduled then acc else acc + file_weight g)
      (Cost.cmd_cost c) (Cost.refs c)
  and file_weight g =
    match Hashtbl.find_opt memo g, Hashtbl.find_opt table g with
    | Some w, _ -> w
    | None, None -> 0
    | None, Some _ when Hashtbl.mem active g -> 0
    | None, Some cmds ->
        Hashtbl.add active g ();
        let w = Cost.sum_lines weigh cmds in
        Hashtbl.remove active g;
        let w = if w > budget && not (is_helper_file g) then 0 else w in
        Hashtbl.replace memo g w;
        w
  in
  fun ~self c ->
    (* a line holds at most one call *)
    if List.mem (self, false) (Cost.refs c) then Cost.cmd_cost c
    else weigh c

let run (files : (string * string list) list)
    : (string * string list) list =
  let budget = budget () in
  let table = Hashtbl.create 64 in
  List.iter (fun (name, cmds) -> Hashtbl.replace table name cmds) files;
  let weigh =
    if by_lines () then (let w = weigh_lines table in fun ~self:_ -> w)
    else weigh_chain ~budget table in
  List.concat_map
    (fun (name, cmds) ->
      if is_helper_file name then [(name, cmds)]
      else split_one ~weigh:(weigh ~self:name) ~budget name cmds)
    files
