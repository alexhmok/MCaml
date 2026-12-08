(* cost.ml — static cost model for CFG instructions.

   Estimates the number of .mcfunction lines a single [Cfg.instr] will
   contribute to its containing function's main body when [codegen_cfg]
   lowers it. The plan in
   [/Users/alexmok/.claude/plans/mcaml-microgpt-inference.md] §1.2 calls
   this the "tick scheduler cost model"; tick_split.ml and tick_guard.ml
   (via main.ml) consume the per-block / per-function summaries to
   decide where to insert tick-split points so a single function
   invocation stays under [maxCommandChainLength].

   This file is pure model + summary helpers. No analyzer driver, no
   split-point insertion.

   NOTE: the CFG-level [estimate]/[estimate_block]/[estimate_func] below
   are the historical ONE-COMMAND-PER-LINE model. Since the chain-cost
   model at the end of this file (default; MCAML_COST_MODEL=lines turns
   it off), tick_split and tick_guard price emitted command text with
   [line_cost]/[file_cost] instead; the CFG estimates now only serve the
   legacy model and MCAML_DUMP_COSTS's drift report. *)

open Cfg

(* Phase F / F5: whole-program constant for the IApply cost formula
   (§13.12 decision 5: "4 + 2 * K_max_captured"). Set once by main.ml
   right after closure_layout.ml computes it (which itself runs right
   after Closure_spec.run, before the Phase 3 loop that consults this
   module) — every [estimate]/[estimate_block]/[estimate_func] call
   during Phase 3 then sees the correct value. Stays 0 (the pre-F5
   placeholder) for any program with no closures at all, matching the
   old hardcoded constant on every canary. This is the one piece of
   mutable state in an otherwise pure cost model; a program-wide
   constant computed once before Phase 3 and read (never rewritten)
   for the rest of the run is the same shape as [Cfg.o0]/[pass_disabled]
   already use elsewhere, just local to this module because nothing
   else needs it. *)
let k_max_captured = ref 0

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
  (* Dynamic-heap ops per §5.3–5.5. Sizes for constant-n alloc depend
     on n (n append lines); this is the conservative per-iteration cost. *)
  | IHeapAllocConst (_, _, n)   -> 2 + n
  | IHeapAlloc _                -> 3
  | IHeapGet _                  -> 5
  | IHeapSet _                  -> 6
  (* Phase B cons ops per §5.1–5.2: ICons is the 5-command inline
     sequence; IHead/ITail each lower to 3 commands via a per-field
     macro helper. *)
  | ICons _                     -> 5
  | IHead _                     -> 3
  | ITail _                     -> 3
  (* Phase D ADT ops: IAdtAlloc mirrors ICons (append + one store per
     field + two counter ops = 3 + #fields); ITagGet/IFieldGet are the
     3-command macro-getter sequence, same as IHead/ITail. *)
  | IAdtAlloc (_, _, args)      -> 3 + List.length args
  | ITagGet _                   -> 3
  | IFieldGet _                 -> 3
  (* Phase C region brackets. Enter is two score ops (save scratch +
     objpool). Exit for primitive return is: call region_truncate_<k>
     helper (1 cmd) + restore two bump counters (2 cmds). Heap returns
     add the walker cost but that lands with C5 — primitive-return
     placeholder estimate here is 3 for the exit. *)
  | IRegionEnter _              -> 2
  | IRegionExit _               -> 3
  (* Phase F closure ops (F5). IClosureMake now has a real, exactly-known
     lowering (cmd_closure_make) whenever an instance survives to
     codegen — priced identically to IAdtAlloc just above (3 + #fields),
     since a closure cell IS an objpool alloc, just with env_<k> fields
     instead of f<k> and a fixed tag. Whether an instance survives at
     all is closure_spec.ml's call (Known instances get rewritten away
     before this model ever runs on them, same as before F5); this arm
     only prices what's actually left in the block. IApply's decision-5
     price is "4 + 2 * K_max_captured", a single whole-program constant
     over every Escaping closure's *capture count* (invisible at an
     individual IApply site — captures live inside the closure cell,
     not in this op's own arg list, so args here are ordinary call
     arguments and must not be conflated with captures). K_max_captured
     is set once by main.ml (via [k_max_captured] above) right after
     closure_layout.ml enumerates every surviving Escaping closure
     shape. *)
  | IClosureMake (_, _, caps)    -> 3 + List.length caps
  | IApply _                     -> 4 + 2 * !k_max_captured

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


(* ---- maxCommandChainLength model (MCAML_COST_MODEL, default "chain") ----

   Everything above counts emitted LINES. Vanilla does not charge per
   line: measured on a vanilla 26.3 server (PR #18, tools/MANUAL_TEST.md
   step 8; sim/sim.py models it exactly) a chain is charged
     - 1 per function invocation (top-level, scheduled, and every
       `function` / `with storage` / `execute … run function` /
       `return run function`); the `function` line costs nothing on top;
     - 1 per `if` / `unless` / `store` execute subcommand anywhere in the
       flattened chain, even after an earlier condition failed;
     - 1 for the terminal command when every condition passed (a failing
       command and a terminal `if` without `run` included);
     - nothing for `return <n>`, the `run` / `return run` wrappers and
       `#` lines; a `$` macro line costs its expansion.
   A guard-heavy flat if/else chain therefore costs up to ~3x its line
   count (graph demo bfs_step: 67653 commands for ~6000 lines run).

   The functions below price a command line from its TEXT — the form the
   tick passes (tick_split, tick_guard) already work on — as an upper
   bound: every terminal is assumed reached (both arms of an if/else
   are charged in full), and a `function` terminal adds the callee
   file's own cost, recursively. A call that re-enters a file already
   being priced (a self-loop's `return run function` back-edge, non-tail
   recursion) is charged its invocation only, so a loop file's cost is
   ONE iteration. That is the number tick_guard wants; it also means a
   call to another loop is priced as a single iteration (the trip count
   is unknown here).

   MCAML_COST_MODEL=lines restores the historical line-count model in
   every consumer (tick_split weights, tick_guard per-iteration costs,
   the outliner's arm-size cap), byte-for-byte. *)

(* MCAML_CHAIN_TARGET: the maxCommandChainLength the tick passes plan
   for — the single knob both default budgets derive from
   (Tick_guard: target - 5536, Tick_split: target - 15536; explicit
   MCAML_TICK_COMMANDS / MCAML_TICK_BUDGET still win). Default 65536,
   stock vanilla; a pack loaded through tools/pack_datapack.py runs with
   10,000,000. *)
let default_chain_target = 65536

let chain_target () : int =
  match Sys.getenv_opt "MCAML_CHAIN_TARGET" with
  | Some s -> (match int_of_string_opt s with
               | Some n when n >= 16 -> n
               | _ -> default_chain_target)
  | None -> default_chain_target

type model = Lines | Chain

let model () : model =
  match Sys.getenv_opt "MCAML_COST_MODEL" with
  | Some "lines" -> Lines
  | _ -> Chain

let legacy () : bool = model () = Lines

type terminal = Cmd | Free | Call of string

let is_int (s : string) : bool =
  let n = String.length s in
  let start = if n > 0 && s.[0] = '-' then 1 else 0 in
  n > start
  && (let rec all i = i >= n || (s.[i] >= '0' && s.[i] <= '9' && all (i + 1))
      in all start)

(* (subcommands charged unconditionally, terminal) of one command. *)
let shape (line : string) : int * terminal =
  let line =
    if String.length line > 0 && line.[0] = '$'
    then String.sub line 1 (String.length line - 1) else line in
  let toks = List.filter (fun t -> t <> "") (String.split_on_char ' ' line) in
  let rec cmd stages = function
    | "execute" :: rest -> exec stages false rest
    | "return" :: "run" :: rest -> cmd stages rest
    | [ "return"; n ] when is_int n -> (stages, Free)
    | "function" :: target :: _ ->
        let pre = "mcaml:" in
        let t =
          if String.starts_with ~prefix:pre target
          then String.sub target (String.length pre)
                 (String.length target - String.length pre)
          else target in
        (stages, Call t)
    | _ -> (stages, Cmd)
  and exec stages last_cond = function
    | "run" :: rest -> cmd stages rest
    | ("if" | "unless") :: rest -> exec (stages + 1) true rest
    | "store" :: rest -> exec (stages + 1) false rest
    | _ :: rest -> exec stages last_cond rest
    | [] ->
        (* No `run`: the last condition is the terminal command (charged
           1 when reached, like any terminal). *)
        if last_cond then (stages - 1, Cmd) else (stages, Cmd)
  in
  cmd 0 toks

let is_comment (c : string) : bool = String.length c > 0 && c.[0] = '#'

(* Upper-bound chain cost of one command line; [callee f] is the cost of
   running file [f]'s lines (its invocation charge is added here). *)
let line_cost ~(callee : string -> int) (line : string) : int =
  if line = "" || is_comment line then 0
  else
    let stages, t = shape line in
    stages + (match t with
              | Cmd -> 1
              | Free -> 0
              | Call f -> 1 + callee f)

let cap = 1 lsl 40

(* [file_cost files root] prices one invocation of [root]'s lines (its
   own invocation charge excluded), recursing into callees present in
   [files]; unknown callees (builtins, files of other programs) cost 0
   beyond their invocation. A call that re-enters a file on the current
   path — [root] included, so a loop's own `return run function` back-
   edge and a recursive `<f>_call<N>` — costs its invocation only.

   A file's cost depends on which files were cut on the way to it (the
   set of files on the current path). A result that cut nothing is
   memoized for every query; one that cut files K is reused only while
   every file in K is on the path again — then it cut at least what it
   cut before, and at most it misses further cuts, which can only make
   it larger: the reuse stays an upper bound and never charges less than
   a fresh walk would (the old single memo could reuse a value with a
   cut that no longer applied, and priced the root's own back-edge as a
   whole extra iteration). Deterministic. *)
let file_cost (files : (string * string list) list) : string -> int =
  let table = Hashtbl.create 64 in
  List.iter (fun (n, cmds) -> Hashtbl.replace table n cmds) files;
  let clean = Hashtbl.create 64 in
  fun root ->
    (* name -> (cost, files cut while pricing it). Reusable while every
       cut file is still active (then the same cuts would happen). *)
    let local = Hashtbl.create 64 in
    let active = Hashtbl.create 16 in
    let rec cost name : int * string list =
      if Hashtbl.mem active name then (0, [ name ])
      else match Hashtbl.find_opt clean name with
      | Some c -> (c, [])
      | None ->
        match Hashtbl.find_opt local name with
        | Some (c, cuts) when List.for_all (Hashtbl.mem active) cuts ->
            (c, cuts)
        | _ ->
          match Hashtbl.find_opt table name with
          | None -> (0, [])
          | Some cmds ->
              Hashtbl.add active name ();
              let cuts = ref [] in
              let callee f =
                let c, k = cost f in
                cuts := List.filter (fun x -> x <> name) k @ !cuts;
                c in
              (* An unguarded `return …` ends the file: later lines
                 never run. *)
              let rec sum acc = function
                | [] -> acc
                | l :: rest ->
                    let acc = min cap (acc + line_cost ~callee l) in
                    if String.starts_with ~prefix:"return " l then acc
                    else sum acc rest in
              let c = sum 0 cmds in
              Hashtbl.remove active name;
              let cuts = List.sort_uniq compare !cuts in
              if cuts = [] then Hashtbl.replace clean name c
              else Hashtbl.replace local name (c, cuts);
              (c, cuts)
    in
    fst (cost root)
