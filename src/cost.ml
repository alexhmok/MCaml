(* cost.ml — static cost model for CFG instructions.

   Estimates the number of .mcfunction lines a single [Cfg.instr] will
   contribute to its containing function's main body when [codegen_cfg]
   lowers it. The plan in
   [/Users/alexmok/.claude/plans/mcaml-microgpt-inference.md] §1.2 calls
   this the "tick scheduler cost model"; tick_split.ml and yield_unwind.ml
   (via main.ml) consume the per-block / per-function summaries to
   decide where to insert tick-split points so a single function
   invocation stays under [maxCommandChainLength].

   This file is pure model + summary helpers. No analyzer driver, no
   split-point insertion. *)

open Cfg

(* What dispatching one closure call costs beyond its argument copies, for
   the program's most expensive closure: Closure_layout.max_overhead, set
   once by main.ml before Phase 3. 0 in a program without closures. *)
let apply_overhead = ref 0
let string_cost : (Str_op.t -> int) ref = ref (fun _ -> 0)

(* The command-chain limit (vanilla's maxCommandChainLength) of the world
   the output will run in: `--chain-limit N` / MCAML_CHAIN_LIMIT, set
   once by main.ml. Default = vanilla's own default. The tick passes
   derive their budgets from it with [share_of_chain_limit]; the margin
   each leaves is proportional, so small limits stay usable. *)
let default_chain_limit = 65536
let chain_limit = ref default_chain_limit

(* [share_of_chain_limit k]: a budget of [k] commands at the default
   limit, scaled to the configured one. *)
let share_of_chain_limit (k : int) : int =
  !chain_limit * k / default_chain_limit

(* Same predicate the lowering itself uses — the cost model must agree
   with codegen_helpers on which binops take the 1-command path. *)
let is_comparison = Codegen_helpers.is_comparison

(* Per-instruction cost. Mirrors the actual lowering rules in
   [codegen_helpers.ml]:
   - [ICopy(d,d)] is elided by codegen_cfg, so it costs 0.
   - Comparison binops emit a single [execute store success] line.
   - Non-comparison binops emit a [d := v1] copy + an in-place op,
     except codegen elides the copy when [d = v1].
   - [ICall] is modeled as the *direct* (no-helper) lowering: param
     sets + function call + optional return copy. The save/restore
     helper, when generated, is a separate .mcfunction file with its
     own line count and is therefore not charged here.
   - [IArrLitDyn] emits one init line plus two lines per element.
   - [IArrGet] (dynamic) is the canonical 3-command sequence
     (set arg / call macro getter / read $arr_result). *)
(* Rounds of `array_cell_fill` assumed in a price: one per binary digit of
   the length, here up to 2^16 elements. *)
let array_fill_rounds = 16
let array_make_cost = 10 + 9 * array_fill_rounds

let estimate (i : instr) : int =
  match i with
  | IConst _                    -> 1
  | ICopy (d, s) when d = s     -> 0
  | ICopy _                     -> 1
  | ICommand _                  -> 1
  | IMark _                     -> 0
  | IBinOp (_, op, _, _) when is_comparison op -> 1
  | IBinOp (d, _, v1, _) when d = v1 -> 1
  | IBinOp _                    -> 2
  | ICall (None, _, args)       -> List.length args + 1
  | ICall (Some d, _, args)     ->
      List.length args + 1 + (if d = "$ret" then 0 else 1)
  | IArrLitConst _              -> 1
  | IArrLitDyn (_, temps)       -> 1 + 2 * List.length temps
  | IArrGetStatic _             -> 1
  | IArrGet _                   -> 3
  | IArrSetStatic _             -> 1
  | IArrSet _                   -> 3
  (* Arrays. [IArrayMake] adds the builder it calls, which runs once per
     binary digit of the length: priced for up to 2^16 elements. *)
  | IArrayConst _               -> 3
  | IArrayMake _                -> 4 + array_make_cost
  | IArrayGet _                 -> 4
  | IArraySet _                 -> 4
  | IArrayLen _                 -> 3
  | IString (_, op)             -> !string_cost op
  | IArrayLit (_, _, vs)        -> 3 + List.length vs
  (* Phase B cons ops per §5.1–5.2: ICons is the 5-command inline
     sequence; IHead/ITail each lower to 3 commands via a per-field
     macro helper (1 or 3 lines when Cell_share shares a copy). *)
  | ICons _                     -> 5
  | IHead _                     -> 3
  | ITail _                     -> 3
  (* Phase D ADT ops: IAdtAlloc mirrors ICons (append + one store per
     field + two counter ops = 3 + #fields); ITagGet/IFieldGet are the
     3-command macro-getter sequence, same as IHead/ITail. *)
  | IAdtAlloc (_, _, args)      -> 3 + List.length args
  | ITagGet _                   -> 3
  | IFieldGet _                 -> 3
  | IFieldSet _                 -> 3
  (* Phase C region brackets. Enter saves the bump
     counter. Exit for primitive return calls region_truncate_<k>. Heap returns
     add the walker cost but that lands with C5 — primitive-return
     placeholder estimate here is 3 for the exit. *)
  | IRegionEnter _              -> 1
  | IRegionExit _               -> 3
  (* Phase F closure ops (F5). IClosureMake now has a real, exactly-known
     lowering (cmd_closure_make) whenever an instance survives to
     codegen — priced identically to IAdtAlloc just above (3 + #fields),
     since a closure cell IS an objpool alloc, just with env_<k> fields
     instead of f<k> and a fixed tag. Whether an instance survives at
     all is closure_spec.ml's call (Known instances get rewritten away
     before this model ever runs on them, same as before F5); this arm
     only prices what's actually left in the block.
     IApply: two copies per argument (staging, trampoline), the $ret
     read-back, and the dispatch. Unlike ICall it includes the runtime
     files it goes through, which no other estimate covers. *)
  | IClosureMake (_, _, caps)    -> 3 + List.length caps
  | IApply (_, _, args)          -> 2 * List.length args + 1 + !apply_overhead

(* Terminator cost. [TTail] lowers to [len(args)] param renames plus
   one [function mcaml:<f>] dispatch. The other terminators are
   structural and emit nothing in [codegen_cfg]. *)
let estimate_term (t : terminator) : int =
  match t with
  | TRet | TJump _ | TBranch _ | TUnreachable -> 0
  | TTail (_, args) -> List.length args + 1

(* Sum of instruction costs plus the terminator cost for a single block.
   Guard chains do NOT add separate lines: codegen composes them into
   the [execute if/unless ... run] prefix on each emitted command, so
   they only lengthen existing lines. *)
let estimate_block (b : block) : int =
  List.fold_left (fun acc i -> acc + estimate i) 0 b.instrs
  + estimate_term b.term


(* Whole-function estimate. Sums every reachable block, plus the
   M4-LICM preheader instructions (which codegen lifts into a wrapper
   .mcfunction) and the wrapper's single dispatch line to [<fname>__body]
   when the preheader is non-empty. Helper save/restore files for
   non-tail calls are NOT included; they live in their own files and
   are charged separately by [estimate] callers that walk the
   [Codegen_cfg.emit] output list. *)
let estimate_func (cfg : cfg_func) : int =
  let body =
    Array.fold_left (fun acc b ->
      if block_is_reachable cfg b then acc + estimate_block b else acc)
      0 cfg.blocks
  in
  let pre =
    List.fold_left (fun acc i -> acc + estimate i) 0 cfg.preheader_instrs
  in
  let dispatch = if cfg.preheader_instrs = [] then 0 else 1 in
  body + pre + dispatch

(* ---- chain cost of emitted command text ----

   The estimates above count emitted LINES of a CFG. What vanilla charges
   against maxCommandChainLength is different (measured on 26.3), so the
   passes that must keep a chain under the limit — tick_split and
   yield_unwind — price the emitted text with these instead. *)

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


(* vanilla 26.3's chain cost of one function line when it runs, as
   measured (verify/tests/chain_cost, sim.py): 1 per execute subcommand
   (if / unless / store — charged even after an earlier one failed), 1
   per function invocation, 1 for a terminal command that is not a
   function call or a `return`. An upper bound: every guard is assumed
   to pass. Callees' own lines are priced by [cost_table]. *)
let cmd_cost (c : string) : int =
  let c = if String.starts_with ~prefix:"$" c then String.sub c 1 (String.length c - 1)
    else c in
  if c = "" || c.[0] = '#' then 0
  else begin
    let words = String.split_on_char ' ' c in
    let subs =
      List.length (List.filter (fun w -> w = "if" || w = "unless" || w = "store")
                     words) in
    let calls = List.length (List.filter (fun (_, sch) -> not sch) (refs c)) in
    let rec last_run i acc =
      match find_from c " run " i with
      | Some j -> last_run (j + 1) (Some j)
      | None -> acc
    in
    let term =
      match last_run 0 None with
      | Some j -> String.sub c (j + 5) (String.length c - j - 5)
      | None -> c
    in
    let rec strip t =
      if String.starts_with ~prefix:"return run " t then
        strip (String.sub t 11 (String.length t - 11))
      else t
    in
    let term = strip term in
    let tcost =
      if String.starts_with ~prefix:"function " term || String.starts_with ~prefix:"return" term
         || String.starts_with ~prefix:"execute " term then 0 else 1
    in
    subs + calls + tcost
  end

(* [sum_lines weigh lines]: the cost of a file whose line [l] costs
   [weigh l] when its guards pass. All lines add up, except the branches
   of the closure dispatcher (`apply_jump`), which end up as one macro line
   that runs exactly one of them: the dearest counts, without its guard. *)
let sum_lines (weigh : string -> int) (lines : string list) : int =
  List.fold_right (fun l rest ->
    if Codegen_helpers.parse_apply_branch l <> None
    then max (weigh l - 1) rest
    else weigh l + rest) lines 0

(* [lines_cost lines]: the lines' chain cost plus, for every call to a
   file in [tbl] that is not in [stop] (files that charge themselves: a
   checkpoint), that file's cost, recursively, once per call. *)
let cost_table ?(mult = fun _ -> 1) (tbl : (string, string list) Hashtbl.t)
    ~(stop : string -> bool) : string list -> int =
  let mult g = if g = "array_cell_fill" then array_fill_rounds else mult g in
  let memo = Hashtbl.create 64 and active = Hashtbl.create 16 in
  let rec lines_cost lines =
    sum_lines (fun l ->
      cmd_cost l
      + List.fold_left (fun a (g, sch) ->
          if sch || stop g || not (Hashtbl.mem tbl g) then a
          else a + mult g * file g)
          0 (refs l)) lines
  and file g =
    match Hashtbl.find_opt memo g with
    | Some v -> v
    | None when Hashtbl.mem active g -> 0
    | None ->
        Hashtbl.add active g ();
        let v = lines_cost (Hashtbl.find tbl g) in
        Hashtbl.remove active g;
        Hashtbl.replace memo g v;
        v
  in
  lines_cost
