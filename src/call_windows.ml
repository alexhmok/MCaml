(* call_windows.ml — call-graph-aware slot windows (PRODUCTION_PLAN 3b).

   Every function's regalloc pool used to start at [$r0], so any callee
   clobbered the low slots every caller also used, and a non-tail call
   with something live across it had to save/restore those slots through
   a [<f>_callN] helper on the [mcaml:stk frames] NBT stack (2k + 4
   commands + the dispatch line per call, 2k + 3 of them NBT operations,
   for k saved slots). Measured on the canary suites, 99% of the saved
   slots really were clobbered by the callee, so "skip slots the callee
   never writes" alone buys nothing: the slots have to be laid out so the
   callee does not write them.

   This pass runs once over the whole table after every function has
   been register-allocated (Phase 3a in main.ml), and gives each function
   a window: its slots [$r0..$r(n-1)] are renamed to
   [$r(base)..$r(base+n-1)], where [base] is above every slot any
   function it can (transitively) call uses. Call-graph SCCs share one
   base (recursion still needs the stack); everything else gets a slot
   range disjoint from all of its callees', so codegen's live-across set
   (filtered through [clobbers]) is empty and the call becomes a direct
   `function mcaml:<g>` — no helper file, no frame. Scoreboard fake
   players are free, so the only cost is more distinct slot names.

   Edges: [ICall] and [TTail] targets, and for [IApply] every closure
   shape's lambda (Closure_layout) — the apply dispatcher can reach any
   of them. A call to a name outside the table (should not happen after
   monomorphize) makes the caller clobber everything.

   [clobbers target slot] answers, for a call site in codegen: can the
   call (Some callee, or None for a closure application) write [slot]?
   It is the union of the windows of every function the callee can
   reach, itself included. Reserved slots never get here (codegen
   filters them first).

   MCAML_NO_CALL_WINDOWS=1 restores the old allocation
   (main.ml then also keeps its old per-function optimize->codegen
   interleaving). Not tied to MCAML_O0: like mutual tail calls it changes
   the runtime calling convention, not the optimization level. *)

open Cfg

let disabled () =
  match Sys.getenv_opt "MCAML_NO_CALL_WINDOWS" with
  | Some "1" -> true
  | _ -> false

let slot_index (s : string) : int option =
  let n = String.length s in
  if n > 2 && s.[0] = '$' && s.[1] = 'r'
     && String.for_all (function '0'..'9' -> true | _ -> false)
          (String.sub s 2 (n - 2))
  then int_of_string_opt (String.sub s 2 (n - 2))
  else None

(* Synchronous function invocations in a raw command: [Some name] for
   `function mcaml:<name>`, [None] for any other target. *)
let command_calls (c : string) : string option list =
  let toks =
    String.split_on_char ' ' c |> List.concat_map (String.split_on_char '\t')
    |> List.filter (fun t -> t <> "") in
  let pre = "mcaml:" in
  let rec go prev acc = function
    | "function" :: target :: rest when prev <> "schedule" ->
        let call =
          if String.starts_with ~prefix:pre target then
            Some (String.sub target (String.length pre)
                    (String.length target - String.length pre))
          else None
        in
        go target (call :: acc) rest
    | t :: rest -> go t acc rest
    | [] -> List.rev acc
  in
  go "" [] toks

type t = {
  clobbers : string option -> string -> bool;
}

let run (fn_table : (string, cfg_func) Hashtbl.t)
    (closure_layout : Closure_layout.t) (order : string list) : t =
  let funcs =
    List.filter (fun f ->
      match Hashtbl.find_opt fn_table f with
      | Some c -> not c.is_template
      | None -> false) order
  in
  let closure_targets =
    Array.to_list closure_layout.Closure_layout.by_code
    |> List.map (fun s -> s.Closure_layout.fname)
  in
  let known f = List.mem f funcs in
  (* Direct edges, plus "calls something unknown". *)
  let edges : (string, string list) Hashtbl.t = Hashtbl.create 64 in
  let unknown : (string, unit) Hashtbl.t = Hashtbl.create 8 in
  List.iter (fun f ->
    let cfg = Hashtbl.find fn_table f in
    let acc = ref [] in
    let add g =
      if known g then (if not (List.mem g !acc) then acc := g :: !acc)
      else Hashtbl.replace unknown f ()
    in
    let add_closures () =
      if closure_targets = [] then Hashtbl.replace unknown f ()
      else List.iter add closure_targets
    in
    Array.iter (fun (b : block) ->
      List.iter (function
        | ICall (_, g, _) -> add g
        | IApply _ -> add_closures ()
        | ICommand c ->
            (* A raw `cmd!` can run a function synchronously
               (`function mcaml:h`, `execute … run function …`,
               `return run function …`, `… with storage …`); that is a
               call edge too. `schedule function` runs on a later tick,
               not inside this call. Anything not a known function
               (another namespace, a #tag, a helper name) clobbers all. *)
            List.iter (function
              (* a failed assertion never comes back *)
              | Some g when Assertion.is_file g -> ()
              | Some g -> add g
              | None -> Hashtbl.replace unknown f ())
              (command_calls c)
        | _ -> ()) b.instrs;
      match b.term with
      | TTail (g, _) when g = apply_target -> add_closures ()
      | TTail (g, _) -> add g
      | _ -> ())
      cfg.blocks;
    Hashtbl.replace edges f (List.rev !acc)) funcs;
  let succs f = try Hashtbl.find edges f with Not_found -> [] in
  (* Tarjan: SCCs come out callees-first (every SCC reachable from a
     component is emitted before it). Deterministic: roots in [order],
     successors in first-occurrence order. *)
  let index = Hashtbl.create 64 and low = Hashtbl.create 64 in
  let on_stack = Hashtbl.create 64 in
  let stack = ref [] and counter = ref 0 and sccs = ref [] in
  let rec strong v =
    Hashtbl.replace index v !counter;
    Hashtbl.replace low v !counter;
    incr counter;
    stack := v :: !stack;
    Hashtbl.replace on_stack v ();
    List.iter (fun w ->
      if not (Hashtbl.mem index w) then begin
        strong w;
        Hashtbl.replace low v (min (Hashtbl.find low v) (Hashtbl.find low w))
      end else if Hashtbl.mem on_stack w then
        Hashtbl.replace low v (min (Hashtbl.find low v) (Hashtbl.find index w)))
      (succs v);
    if Hashtbl.find low v = Hashtbl.find index v then begin
      let rec pop acc =
        match !stack with
        | w :: rest ->
            stack := rest;
            Hashtbl.remove on_stack w;
            if w = v then w :: acc else pop (w :: acc)
        | [] -> acc
      in
      sccs := pop [] :: !sccs
    end
  in
  List.iter (fun f -> if not (Hashtbl.mem index f) then strong f) funcs;
  let sccs = List.rev !sccs in            (* callees first *)
  let base = Hashtbl.create 64 and top = Hashtbl.create 64 in
  let slots f = (Hashtbl.find fn_table f).slot_count in
  List.iter (fun comp ->
    let ext_top =
      List.fold_left (fun acc m ->
        List.fold_left (fun acc g ->
          if List.mem g comp then acc
          else max acc (Hashtbl.find top g)) acc (succs m)) 0 comp
    in
    let width = List.fold_left (fun acc m -> max acc (slots m)) 0 comp in
    List.iter (fun m ->
      Hashtbl.replace base m ext_top;
      Hashtbl.replace top m (ext_top + width)) comp)
    sccs;
  (* Rename every function's slots into its window. *)
  List.iter (fun f ->
    let b0 = Hashtbl.find base f in
    if b0 > 0 then begin
      let cfg = Hashtbl.find fn_table f in
      let rw v =
        match slot_index v with
        | Some k -> Printf.sprintf "$r%d" (k + b0)
        | None -> v
      in
      Array.iter (fun (b : block) ->
        b.instrs <- List.map (map_instr_vregs rw) b.instrs;
        b.term <- map_term_vregs rw b.term;
        b.guards <- List.map (fun (v, p) -> (rw v, p)) b.guards) cfg.blocks;
      cfg.preheader_instrs <- List.map (map_instr_vregs rw) cfg.preheader_instrs;
      Debuginfo.rebase f rw
    end) funcs;
  (* Reachable sets (callee included) and their slot intervals. *)
  let reach_memo : (string, (int * int) list * bool) Hashtbl.t = Hashtbl.create 64 in
  let reach f =
    match Hashtbl.find_opt reach_memo f with
    | Some r -> r
    | None ->
        let seen = Hashtbl.create 16 in
        let rec go g =
          if not (Hashtbl.mem seen g) then begin
            Hashtbl.add seen g ();
            List.iter go (succs g)
          end
        in
        go f;
        let ivs = Hashtbl.fold (fun g () acc ->
          (Hashtbl.find base g, Hashtbl.find base g + slots g) :: acc) seen [] in
        let unk = Hashtbl.fold (fun g () acc -> acc || Hashtbl.mem unknown g) seen false in
        let r = (ivs, unk) in
        Hashtbl.replace reach_memo f r;
        r
  in
  let clobbers target slot =
    match slot_index slot with
    | None -> true
    | Some k ->
        let hit g =
          if not (known g) then true
          else
            let ivs, unk = reach g in
            unk || List.exists (fun (lo, hi) -> lo <= k && k < hi) ivs
        in
        (match target with
         | Some g -> hit g
         | None -> closure_targets = [] || List.exists hit closure_targets)
  in
  { clobbers }
