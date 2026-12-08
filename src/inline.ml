(* inline.ml — M3c-1b: leaf-function inlining.

   Runs between cfg_build and optimize+regalloc. Given a table of already-
   lowered cfg_funcs, splices every call to a leaf callee into the caller
   and mutates the table in place.

   Leaf = contains zero ICall instructions AND zero TTail terminators. The
   TTail exclusion matters because TCO-converted self-recursive functions
   have no ICall but still carry TTail; inlining one of those into a
   different function would re-emit the original tail-call at a non-tail
   position — wrong and also nonsense semantically.

   Splice mechanics (see mcaml-m3c-inlining.md §"Mechanics"):
     1. Split caller block B at the ICall. Head keeps instrs [0..i-1] and
        jumps to the inlined entry. A new "kont" block holds [i+1..] with
        B's original terminator.
     2. Clone every callee block. Each clone lives at a fresh label
        n_old + callee_label in the caller's label space.
     3. Rewrite vregs in the clones:
          - $ret           -> $ret (reserved — knormal already emits
                              ICall(None, f, args); ICopy(d, $ret) so the
                              caller reads the return via $ret after the
                              inlined body runs. Don't redirect it.)
          - $arr_result    -> $arr_result (reserved slot, shared)
          - param_i        -> caller's i-th call arg
          - any other vreg -> "$in<event>_<original>"
     4. Rewrite terminators:
          - TRet           -> TJump kont_label
          - TJump l        -> TJump (clone_label_of l)
          - TBranch ...    -> same, with cond rewritten, labels clone-mapped
     5. Compose guards: clone.guards = caller_block.guards @ rewritten
        callee_clone.guards. This keeps the inlined body under all the
        enclosing branches of the call site, and still preserves the
        callee's own internal branching structure.
     6. Rebuild caller.blocks: old_blocks ++ cloned_blocks ++ [kont].
        Recompute preds. *)

open Cfg

let max_leaf_size = 30
let max_caller_growth = 3     (* hard cap: post-inline size / initial size *)

let event_counter = ref 0
let fresh_event () = let e = !event_counter in incr event_counter; e

(* ---- classification ---- *)

let is_leaf (f : cfg_func) : bool =
  (* Phase C: region-containing functions are never leaves from the
     inliner's perspective. Inlining two region-bearing bodies into the
     same caller would let their level-0 save slots collide — the same
     hazard that keeps nested `region` across call boundaries out of
     v1. Also, region-containing functions can only be public entry
     points (enforced in main.ml), and public entries are never
     inlinable targets anyway, so this is belt-and-braces. *)
  Array.for_all (fun (b : block) ->
    List.for_all (fun i ->
      match i with
      | ICall _ -> false
      | IRegionEnter _ | IRegionExit _ -> false
      | _ -> true) b.instrs
    && (match b.term with TTail _ -> false | _ -> true)
  ) f.blocks

(* IMark debug markers don't count: they must not change any inlining
   decision (threshold or growth cap). *)
let size_of (f : cfg_func) : int =
  Array.fold_left (fun acc (b : block) ->
    acc + List.length
            (List.filter (function IMark _ -> false | _ -> true) b.instrs))
    0 f.blocks

(* ---- vreg rewriting ---- *)

let is_ref_slot v = String.starts_with ~prefix:"$ref_" v

let make_rewriter ~event_id ~(args : vreg array) : vreg -> vreg =
  let prefix = Printf.sprintf "$in%d_" event_id in
  fun v ->
    if v = "$ret" || v = "$arr_result" || v = "$tick_iters" || is_ref_slot v then v
    else
      match param_index v with
      | Some idx when idx >= 0 && idx < Array.length args -> args.(idx)
      | _ -> prefix ^ v

let rewrite_guards (rw : vreg -> vreg) (gs : (vreg * polarity) list) =
  List.map (fun (v, p) -> (rw v, p)) gs

let rewrite_term ~(label_map : label -> label) ~(kont_label : label)
    (rw : vreg -> vreg) (t : terminator) : terminator =
  match t with
  | TRet -> TJump kont_label
  | TJump l -> TJump (label_map l)
  | TBranch (c, lt, le, lj) ->
      TBranch (rw c, label_map lt, label_map le, label_map lj)
  | TTail (f, args) -> TTail (f, List.map rw args)
  | TUnreachable -> TUnreachable

(* ---- preds recompute (no instr reversal — unlike cfg_build.finalize_all) ---- *)

let recompute_preds : block array -> unit = Cfg.populate_preds

(* ---- one splice event ---- *)

let rec split_at n xs =
  if n <= 0 then ([], xs)
  else match xs with
    | [] -> ([], [])
    | x :: rest ->
        let (a, b) = split_at (n - 1) rest in
        (x :: a, b)

let find_call
    (caller : cfg_func) (is_inlinable : string -> bool)
  : (int * int * vreg option * string * vreg list) option =
  let result = ref None in
  (try
     Array.iter (fun (b : block) ->
       List.iteri (fun i instr ->
         match instr with
         | ICall (dest, fname, args) when is_inlinable fname ->
             result := Some (b.label, i, dest, fname, args);
             raise Exit
         | _ -> ()
       ) b.instrs
     ) caller.blocks
   with Exit -> ());
  !result

let splice_once
    (caller : cfg_func) (callee : cfg_func)
    ~(block_idx : int) ~(instr_idx : int)
    ~(args : vreg list) : cfg_func =
  let event_id = fresh_event () in
  let args_arr = Array.of_list args in
  let rw = make_rewriter ~event_id ~args:args_arr in

  let n_old = Array.length caller.blocks in
  let n_callee = Array.length callee.blocks in
  let clone_label_of l = n_old + l in
  let kont_label = n_old + n_callee in
  let label_map = clone_label_of in

  let b_src = caller.blocks.(block_idx) in
  let b_guards = b_src.guards in

  let (head, tail_with_call) = split_at instr_idx b_src.instrs in
  let tail = match tail_with_call with _ :: rest -> rest | [] -> [] in

  let kont = {
    label  = kont_label;
    instrs = tail;
    term   = b_src.term;
    preds  = [];
    guards = b_guards;
  } in

  b_src.instrs <- head;
  b_src.term <- TJump (clone_label_of callee.entry);

  let cloned = Array.map (fun (cb : block) ->
    let new_instrs = List.map (map_instr_vregs rw) cb.instrs in
    let new_term = rewrite_term ~label_map ~kont_label rw cb.term in
    let new_guards = b_guards @ rewrite_guards rw cb.guards in
    {
      label  = clone_label_of cb.label;
      instrs = new_instrs;
      term   = new_term;
      preds  = [];
      guards = new_guards;
    }
  ) callee.blocks in

  let total = n_old + n_callee + 1 in
  let new_blocks = Array.make total (make_block 0) in
  Array.blit caller.blocks 0 new_blocks 0 n_old;
  Array.blit cloned 0 new_blocks n_old n_callee;
  new_blocks.(kont_label) <- kont;

  recompute_preds new_blocks;

  { caller with blocks = new_blocks }

(* ---- top-level driver ---- *)

let run (table : (string, cfg_func) Hashtbl.t) : unit =
  let initial_sizes : (string, int) Hashtbl.t = Hashtbl.create 16 in
  Hashtbl.iter (fun name cfg ->
    Hashtbl.add initial_sizes name (size_of cfg)) table;

  (* Leaves are classified on the initial snapshot. We don't re-classify
     after inlining because (a) a leaf that got inlined into still stays
     a leaf; (b) we don't chase inlined-into-inlined chains in M3c-1. *)
  let leaf_set : (string, unit) Hashtbl.t = Hashtbl.create 8 in
  Hashtbl.iter (fun name cfg ->
    if (not cfg.is_template)
       && is_leaf cfg && size_of cfg <= max_leaf_size then
      Hashtbl.add leaf_set name ()
  ) table;

  let caller_names = Hashtbl.fold (fun k _ acc -> k :: acc) table [] in
  List.iter (fun caller_name ->
    let caller0 = Hashtbl.find table caller_name in
    if caller0.is_template then () else
    let initial = Hashtbl.find initial_sizes caller_name in
    let cap = initial * max_caller_growth in
    let keep_going = ref true in
    while !keep_going do
      let caller = Hashtbl.find table caller_name in
      if size_of caller > cap then keep_going := false
      else
        let is_inlinable n =
          n <> caller_name
          && Hashtbl.mem leaf_set n
          && Hashtbl.mem table n
        in
        match find_call caller is_inlinable with
        | None -> keep_going := false
        | Some (bl, i, _dest, callee_name, args) ->
            let callee = Hashtbl.find table callee_name in
            let new_caller =
              splice_once caller callee
                ~block_idx:bl ~instr_idx:i ~args
            in
            Hashtbl.replace table caller_name new_caller
    done
  ) caller_names

(* ---- P2: post-optimize re-inline round ---- *)

(* Optimizer plan P2. Phase 2a runs on raw, pre-optimize CFGs, so a
   [__for] helper is never a leaf there (it still loops) and a
   monomorphized array helper is far over [max_leaf_size] before M3a.
   After Phase 3's optimize sweep a fully unrolled helper IS a small
   leaf, and so, once that helper is spliced in, is its caller: the dot
   chain main_test -> dot__arr1_arr2 -> dot__for1__arr1_arr2 collapses
   into main_test, whose array literals then meet their static reads in
   one function and SROA can promote them.

   [run_post] differs from [run] in four ways:
     - Sizes and leafness are measured on REACHABLE blocks only (the
       unroller leaves its dead original body, stale self-[TTail]
       included, in the CFG — see [Cfg.block_is_reachable]); IMark
       never counts. Unreachable callee blocks are cloned as empty
       [TUnreachable] blocks, so a stale TTail never enters the caller.
     - Callees are processed before callers (post-order over the
       reachable ICall graph) and leafness is re-evaluated on the
       current table, so chains collapse. A function that received an
       inline is re-run through [m3a] (passed in by the driver) before
       any caller looks at its size.
     - Growth cap: max (3 * initial, initial + 40), initial = the
       caller's post-optimize size.
     - A callee's [preheader_instrs] (LICM/SR wrapper code: it runs once
       per call, before the body) are spliced in front of the cloned
       entry block.
   Afterwards every non-template function that no longer has a caller
   and is not [keep] (user-written functions and closure targets: the
   driver's provenance test) is REMOVED from the table: an internal
   helper whose every call site was inlined is dead, and leaving it in
   the table would keep SROA's cross-function escape gate closed on the
   arrays it touches. Returns the removed names. *)

let reachable_size (f : cfg_func) : int =
  Array.fold_left (fun acc (b : block) ->
    if block_is_reachable f b then
      acc + List.length
              (List.filter (function IMark _ -> false | _ -> true) b.instrs)
    else acc)
    0 f.blocks

let is_reachable_leaf (f : cfg_func) : bool =
  Array.for_all (fun (b : block) ->
    not (block_is_reachable f b)
    || (List.for_all (function
          | ICall _ | IRegionEnter _ | IRegionExit _ -> false
          | _ -> true) b.instrs
        && (match b.term with TTail _ -> false | _ -> true))
  ) f.blocks

let reachable_callees (f : cfg_func) : string list =
  Array.fold_left (fun acc (b : block) ->
    if block_is_reachable f b then
      List.fold_left (fun acc i ->
        match i with
        | ICall (_, g, _) when not (List.mem g acc) -> g :: acc
        | _ -> acc) acc b.instrs
    else acc) [] f.blocks
  |> List.rev

(* Like [splice_once], with the callee's unreachable blocks blanked and
   its preheader prepended to the cloned entry. Unlike Phase 2a, this
   round also meets calls with a destination ([ICall (Some d, ..)] —
   closure_spec's rewritten applies, and calls Phase 2a already spliced
   out of a callee): the result arrives in [$ret], so the continuation
   starts with [d := $ret]. *)
let splice_post (caller : cfg_func) (callee : cfg_func)
    ~block_idx ~instr_idx ~dest ~args : cfg_func =
  let blanked =
    Array.map (fun (b : block) ->
      if block_is_reachable callee b then
        if b.label = callee.entry then
          { b with instrs = callee.preheader_instrs @ b.instrs }
        else b
      else { (make_block b.label) with term = TUnreachable })
      callee.blocks
  in
  let kont_label = Array.length caller.blocks + Array.length callee.blocks in
  let f =
    splice_once caller { callee with blocks = blanked; preheader_instrs = [] }
      ~block_idx ~instr_idx ~args
  in
  (match dest with
   | Some d when d <> "$ret" ->
       let k = f.blocks.(kont_label) in
       k.instrs <- ICopy (d, "$ret") :: k.instrs
   | _ -> ());
  f

(* Fuse straight-line [TJump] chains that splicing leaves behind
   (caller head -> inlined entry -> ... -> kont): M3a is per block, so
   without this a constant defined in the caller never meets the inlined
   arithmetic that reads it. A block [a] ending in [TJump b] absorbs [b]
   when [b] is not the entry, [a] is [b]'s only predecessor, both carry
   the same guard chain, and no [TBranch] names [b] (as an arm or as the
   merge label codegen's layout walks to). [b] is left in place empty
   and unreachable so labels stay array indices. *)
let merge_straight_line (f : cfg_func) : unit =
  let named_by_branch l =
    Array.exists (fun (b : block) ->
      match b.term with
      | TBranch (_, lt, le, lj) -> lt = l || le = l || lj = l
      | _ -> false) f.blocks
  in
  let progress = ref true in
  while !progress do
    progress := false;
    Array.iter (fun (a : block) ->
      if block_is_reachable f a then
        match a.term with
        | TJump l when l <> f.entry && l <> a.label ->
            let b = f.blocks.(l) in
            if b.preds = [a.label] && b.guards = a.guards
               && not (named_by_branch l) then begin
              a.instrs <- a.instrs @ b.instrs;
              a.term <- b.term;
              b.instrs <- [];
              b.term <- TUnreachable;
              populate_preds f.blocks;
              progress := true
            end
        | _ -> ()) f.blocks
  done

let run_post ~(m3a : cfg_func -> unit) ~(keep : string -> bool)
    ~(order : string list) (table : (string, cfg_func) Hashtbl.t)
  : string list =
  (* Post-order over the call graph, roots in [order]. *)
  let visited = Hashtbl.create 32 in
  let post = ref [] in
  let rec visit n =
    if not (Hashtbl.mem visited n) then begin
      Hashtbl.add visited n ();
      match Hashtbl.find_opt table n with
      | Some f when not f.is_template ->
          List.iter visit (reachable_callees f);
          post := n :: !post
      | _ -> ()
    end
  in
  List.iter visit order;
  let post = List.rev !post in
  let inlinable caller_name n =
    n <> caller_name
    && (match Hashtbl.find_opt table n with
        | Some g ->
            (not g.is_template) && is_reachable_leaf g
            && reachable_size g <= max_leaf_size
        | None -> false)
  in
  List.iter (fun name ->
    let f0 = Hashtbl.find table name in
    let initial = reachable_size f0 in
    let cap = max (initial * max_caller_growth) (initial + 40) in
    let changed = ref false in
    let keep_going = ref true in
    while !keep_going do
      let caller = Hashtbl.find table name in
      if reachable_size caller > cap then keep_going := false
      else
        (* [find_call] scans every block; restrict it to reachable ones
           by rejecting calls found in dead blocks. *)
        let found = ref None in
        (try
           Array.iter (fun (b : block) ->
             if block_is_reachable caller b then
               List.iteri (fun i instr ->
                 match instr with
                 | ICall (dest, g, args) when inlinable name g ->
                     found := Some (b.label, i, dest, g, args); raise Exit
                 | _ -> ()) b.instrs) caller.blocks
         with Exit -> ());
        match !found with
        | None -> keep_going := false
        | Some (bl, i, dest, g, args) ->
            let callee = Hashtbl.find table g in
            Hashtbl.replace table name
              (splice_post caller callee ~block_idx:bl ~instr_idx:i ~dest
                 ~args);
            changed := true
    done;
    if !changed then begin
      let f = Hashtbl.find table name in
      merge_straight_line f;
      m3a f
    end
  ) post;
  (* Dead internal helpers. Iterate: removing one may orphan another
     (its only caller was itself dead). Only reachable blocks count: the
     unroller's stale original body still names the helper it used to
     call, but is never emitted. *)
  let referenced () =
    let r = Hashtbl.create 32 in
    Hashtbl.iter (fun name (f : cfg_func) ->
      if not f.is_template then
        Array.iter (fun (b : block) ->
          if block_is_reachable f b then begin
          List.iter (function
            | ICall (_, g, _) | IClosureMake (_, g, _) ->
                if g <> name then Hashtbl.replace r g ()
            | _ -> ()) b.instrs;
          (match b.term with
           | TTail (g, _) when g <> name -> Hashtbl.replace r g ()
           | _ -> ())
          end
        ) f.blocks
    ) table;
    r
  in
  let mentioned_in_commands name =
    let needle = "mcaml:" ^ name in
    let hit = ref false in
    Hashtbl.iter (fun _ (f : cfg_func) ->
      Array.iter (fun (b : block) ->
        List.iter (function
          | ICommand c ->
              (* Whole-name match: next char must end the name. *)
              let lc = String.length c and ln = String.length needle in
              let rec scan i =
                if i + ln > lc then ()
                else if String.sub c i ln = needle
                     && (i + ln = lc
                         || not (match c.[i + ln] with
                                 | 'a'..'z' | '0'..'9' | '_' | '/' | '.' | '-' -> true
                                 | _ -> false))
                then hit := true
                else scan (i + 1)
              in
              scan 0
          | _ -> ()) b.instrs) f.blocks) table;
    !hit
  in
  let removed = ref [] in
  let progress = ref true in
  while !progress do
    progress := false;
    let r = referenced () in
    let dead =
      Hashtbl.fold (fun name (f : cfg_func) acc ->
        if (not f.is_template) && not (keep name)
           && not (Hashtbl.mem r name)
           && not (mentioned_in_commands name)
        then name :: acc else acc) table []
      |> List.sort compare
    in
    List.iter (fun n ->
      Hashtbl.remove table n;
      removed := n :: !removed;
      progress := true) dead
  done;
  List.rev !removed
