(* cfg.ml — Control-flow graph IR for MCaml (Milestone 2).

   Lowered from knormal.kexpr by cfg_build.ml. Consumed by liveness.ml,
   regalloc_cfg.ml, and codegen_cfg.ml.

   Non-SSA. Join-point vregs are guaranteed shared by knormal's
   normalize_to-dest pattern, which pushes the same dest into both branches
   of a KIf at the leaves. If future passes break that invariant they must
   insert ICopy fix-ups in predecessors.

   Key invariants to preserve across every pass:

   - Reserved vregs ($ret, param_N, $arr_result) are never rewritten.
   - IArrGet has a hidden write to $arr_result via the macro helper it
     expands to at codegen time. No pass may reorder IArrGet with other
     instructions that read or write $arr_result.
   - The guard chain (list of enclosing TBranch conds) attached to a block
     at lowering time is the source of truth for both liveness (which pins
     every guard cond as an implicit use of every instr in the block) and
     codegen (which prefixes every emitted command with execute if/unless
     clauses for each guard chain entry). *)

(* A/B optimization toggles. Every optimization pass reads its
   MCAML_NO_<NAME>=1 kill switch through [pass_disabled] so that the
   umbrella flag MCAML_O0=1 disables all of them at once — the
   unoptimized-baseline mode for measuring how much the optimizer
   saves. O0 covers optimization passes ONLY: monomorphize (required
   for array-param programs to compile at all), tick_split and
   the scheduler (server-protection mechanisms, not optimizations) run
   regardless and keep their own independent flags. The helper lives
   here because cfg.ml is the one module every pass already depends
   on; it is not otherwise CFG-related. *)
let o0 =
  try Sys.getenv "MCAML_O0" = "1" with Not_found -> false

(* [TTail (apply_target, closure :: args)]: a tail call through a closure
   value (Mutual_tail). Not a function name: codegen lowers it to the
   shared `apply` dispatcher, and any scan of [TTail] targets must take
   it as reaching every lambda, like [IApply]. *)
let apply_target = "$apply"

let pass_disabled (env_name : string) : bool =
  o0 || (try Sys.getenv env_name = "1" with Not_found -> false)

type label = int
type vreg  = string
type aid   = string

type polarity = Pos | Neg

(* Phase A (dynamic memory): dynamic arrays live in one of two flat-int
   storage pools distinct from the per-aid static array storage. The pool
   tag is [Ast.heap_pool] — defined in ast.ml so codegen_helpers (which
   precedes cfg in the build order) can reference it too. Opaque to every
   existing pass; copy_prop/inline/unroll/regalloc/monomorphize only
   rewrite the vreg operands. *)

type instr =
  | IConst        of vreg * int
  | ICopy         of vreg * vreg
  | ICommand      of string
  | IMark         of Srcloc.t  (* MCAML_DEBUG_INFO only: source position of what follows; no def, no use, no runtime effect; codegen emits a `# file:line` comment. Passes must not let it influence any decision (sizes, shapes, positions). *)
  | IBinOp        of vreg * Ast.binop * vreg * vreg
  | ICall         of vreg option * string * vreg list
  | IArrLitConst  of aid * int list
  | IArrLitDyn    of aid * vreg list
  | IArrGetStatic of vreg * aid * int
  | IArrGet       of vreg * aid * vreg
  | IArrSetStatic of aid * int * vreg      (* storage[aid][k] := val, side-effecting *)
  | IArrSet       of aid * vreg * vreg     (* storage[aid][idx] := val, side-effecting *)
  (* Arrays: an objpool cell {a: [x0, x1, ...]}, the handle its index.
     Side-effecting (allocation, NBT write, or the hidden $arr_result
     write of a macro read): DCE and CSE leave them alone. An array is
     mutable, so a read may never move across an [IArraySet] or a call. *)
  | IArrayConst     of vreg * int * int                (* d := new array of n copies of the constant k *)
  | IArrayMake      of vreg * vreg * vreg              (* d := new array of n copies of x *)
  | IArrayGet       of vreg * vreg * vreg              (* d := a.(i) *)
  | IArraySet       of vreg * vreg * vreg              (* a.(i) <- x *)
  | IArrayLen       of vreg * vreg                     (* d := length of a *)
  | IString         of vreg option * Str_op.t
  | IArrayLit       of vreg * int list * (int * vreg) list
      (* d := new array of these constants, then element i := v for each pair *)
  (* Phase B cons-list ops. Cons cells live in the unified objpool
     (tag-discriminated compound cells {tag:1, h, t} per §13.5),
     like arrays. ICons bumps $objpool_next
     and writes NBT (side-effecting). IHead/ITail read via per-field
     macro helpers (mirror IArrGet's hidden $arr_result write). *)
  | ICons           of vreg * vreg * vreg              (* d := cons(h, t), side-effecting *)
  | IHead           of vreg * vreg                     (* d := head(c) *)
  | ITail           of vreg * vreg                     (* d := tail(c) *)
  (* Phase D / D5 ADT ops. Cells are {tag: <ctor id>, f0, f1, ...} in
     the unified objpool (§13.5 option a). IAdtAlloc bumps
     $objpool_next and writes NBT (side-effecting, 3 + #fields cmds —
     the tag is a codegen-time constant riding in the append literal).
     ITagGet/IFieldGet read via macro helpers (obj_tag / obj_f<k>,
     3 cmds each) and mirror IArrGet's hidden $arr_result write. *)
  | IAdtAlloc       of vreg * int * vreg list          (* d := alloc {tag, f0..fn} *)
  | ITagGet         of vreg * vreg                     (* d := cells[c].tag *)
  | IFieldGet       of vreg * vreg * int               (* d := cells[c].f<k> *)
  (* A ref is a cell with one field. Side-effecting, and any other handle
     may name the same cell: no field read may move across it. *)
  | IFieldSet       of vreg * int * vreg               (* cells[c].f<k> := v *)
  (* Phase C region brackets. [IRegionEnter k] snapshots
     $objpool_next into $region_save_<k>_* ; [IRegionExit (k, ret, typ)]
     copies the return value into the parent arena (via a per-[typ]
     deep-copy walker, if the type carries heap handles), truncates the
     two pools back to their saved marks, and restores the bump counters.
     Both are side-effecting. [IRegionExit] reads [ret] (if [Some]) but
     the slot is also written in place — after the walker runs and the
     truncation renumbers surviving cells, the exit rewrites [ret] to
     the shifted handle. Level [k] is capped at 3 (4-level ceiling per
     §4.1). Every existing pass treats these as opaque side-effecting
     instructions with at most one read operand — same treatment as
     IArrSet/ICons. *)
  | IRegionEnter    of int                                       (* level k *)
  | IRegionExit     of int * vreg option * Ast.typ               (* k, return vreg, return type *)
  (* Phase F closure ops (F2 completion / F3-F4). A closure value must be
     lowerable UNIFORMLY at knormal/cfg_build time, before F3's whole-
     program escape analysis has run — knormal cannot yet know whether a
     given lambda will end up Known or Escaping. [IClosureMake] is
     therefore a plain, non-side-effecting value-producing op (like
     IBinOp/ICopy), NOT an eager objpool allocation: it commits to no
     runtime representation of its own. [IApply] is the uniform call-
     through-a-runtime-value op (decision 5's already-named op).
     Closure_spec.ml (F3+F4) rewrites every *Known*-classified
     (d, lam_fname, IApply) triple in place into an ordinary ICall against
     [lam_fname] (same-function) or a specialized clone (cross-function
     single hop), which drops the last use of the originating
     [IClosureMake] — because that op is NOT side-effecting, the ordinary
     M3a DCE fixed point that runs right after in Phase 3 deletes it for
     free, which is what makes a Known lambda's defunctionalization
     genuinely zero-cost (no cell ever allocated) rather than merely
     dead-but-still-emitted. Any [IClosureMake]/[IApply] pair that
     SURVIVES to codegen is therefore provably Escaping (or budget-
     exceeded), and hits a loud "lands in F5" stub in codegen_cfg.ml —
     same posture B4 used for ICons before B6, C1 used for Region before
     C3. [IApply] itself IS side-effecting (dce.ml): calling through an
     unresolved closure value may run arbitrary code, exactly like ICall. *)
  | IClosureMake    of vreg * string * vreg list      (* d := make_closure(lam_fname, captures) *)
  | IApply          of vreg option * vreg * vreg list (* dest, closure_vreg, args *)

type terminator =
  | TRet
  | TJump   of label
  | TBranch of vreg * label * label * label  (* cond, then, else, join *)
  | TTail   of string * vreg list            (* tail call, new params: a self
                                                loop until Phase 3; Mutual_tail
                                                adds tail calls to OTHER
                                                functions after optimize *)
  | TUnreachable                             (* defensive: unreachable block *)

type block = {
  label          : label;
  mutable instrs : instr list;       (* forward order after seal *)
  mutable term   : terminator;
  mutable preds  : label list;       (* populated by a post-pass *)
  mutable guards : (vreg * polarity) list;
    (* guard chain from enclosing branches, outermost first *)
}

type cfg_func = {
  fname              : string;
  params             : (string * Ast.typ) list; (* debug provenance only *)
  entry              : label;
  mutable blocks     : block array;  (* blocks.(i).label = i *)
  mutable slot_count : int;          (* filled by regalloc *)
  mutable preheader_instrs : instr list;
    (* M4 §2 LICM: instructions hoisted out of a self-tail-call loop.
       When non-empty, codegen emits two files: a wrapper file
       [<fname>.mcfunction] containing these instructions followed by
       a [function mcaml:<fname>__body] dispatch, and a body file
       [<fname>__body.mcfunction] containing the rest of the function.
       Self-tail-call [TTail (fname, _)] terminators inside the body
       are retargeted to [<fname>__body] so the back-edge skips the
       hoisted preheader code. Empty for every function until LICM
       runs and finds something to hoist. *)
  mutable is_template : bool;
    (* True when this function has array/matrix parameters that haven't
       been monomorphized yet. Templates are never emitted directly;
       they only survive until Phase 2b, which clones them per call
       site and rewrites [#paramN] sentinel aids with concrete storage
       ids. *)
}

(* ---- small helpers ---- *)

let make_block (label : label) : block = {
  label;
  instrs = [];
  term = TUnreachable;
  preds = [];
  guards = [];
}

let add_instr (b : block) (i : instr) : unit =
  b.instrs <- i :: b.instrs

(* Call this after a block has finished accepting instructions to flip
   [instrs] into forward order. cfg_build.ml seals the block at the same
   time it sets the terminator; we avoid doing the reversal there and keep
   it as a single post-lowering walk over all blocks. *)
let finalize_block (b : block) : unit =
  b.instrs <- List.rev b.instrs

let block_is_sealed (b : block) : bool =
  match b.term with TUnreachable -> false | _ -> true

(* Read-only successors of a block's terminator. *)
let succs (t : terminator) : label list =
  match t with
  | TRet | TUnreachable -> []
  | TJump l -> [l]
  | TBranch (_, lt, le, _) -> [lt; le]  (* merge is not a successor of this block *)
  | TTail (_, _) -> []                  (* tail jump leaves the CFG via function call *)

(* Vregs used by a terminator. *)
let term_uses (t : terminator) : vreg list =
  match t with
  | TRet | TJump _ | TUnreachable -> []
  | TBranch (c, _, _, _) -> [c]
  | TTail (_, args) -> args

(* Vregs defined by an instruction. Returns the at-most-one destination. *)
let instr_def (i : instr) : vreg option =
  match i with
  | IConst (d, _)           -> Some d
  | ICopy (d, _)            -> Some d
  | ICommand _ | IMark _    -> None
  | IBinOp (d, _, _, _)     -> Some d
  | ICall (d_opt, _, _)     -> d_opt
  | IArrLitConst _          -> None
  | IArrLitDyn _            -> None
  | IArrGetStatic (d, _, _) -> Some d
  | IArrGet (d, _, _)       -> Some d
  | IArrSetStatic _         -> None
  | IArrSet _               -> None
  | IArrayConst (d, _, _) | IArrayMake (d, _, _)
  | IArrayGet (d, _, _) | IArrayLen (d, _) | IArrayLit (d, _, _) -> Some d
  | IArraySet _ | IFieldSet _ -> None
  | IString (d, _)          -> d
  | ICons (d, _, _)         -> Some d
  | IHead (d, _)            -> Some d
  | ITail (d, _)            -> Some d
  | IAdtAlloc (d, _, _)     -> Some d
  | ITagGet (d, _)          -> Some d
  | IFieldGet (d, _, _)     -> Some d
  | IRegionEnter _          -> None
  | IRegionExit _           -> None
  | IClosureMake (d, _, _)  -> Some d
  | IApply (d_opt, _, _)    -> d_opt

(* Vregs read by an instruction. Does NOT include guard-chain pinning —
   that's applied by liveness as an augmentation, not an instruction
   property. Does NOT include the implicit $arr_result write by IArrGet
   (reserved slot, never in a liveness set). *)
let instr_uses (i : instr) : vreg list =
  match i with
  | IConst _                -> []
  | ICopy (_, v)            -> [v]
  | ICommand _ | IMark _    -> []
  | IBinOp (_, _, a, b)     -> [a; b]
  | ICall (_, _, args)      -> args
  | IArrLitConst _          -> []
  | IArrLitDyn (_, temps)   -> temps
  | IArrGetStatic _         -> []
  | IArrGet (_, _, idx)     -> [idx]
  | IArrSetStatic (_, _, v) -> [v]
  | IArrSet (_, idx, v)     -> [idx; v]
  | IArrayConst _           -> []
  | IArrayMake (_, x, y) | IArrayGet (_, x, y) -> [x; y]
  | IArraySet (a, i, v)     -> [a; i; v]
  | IArrayLen (_, a)        -> [a]
  | IString (_, op)         -> Str_op.vregs op
  | IArrayLit (_, _, vs)    -> List.map snd vs
  | ICons (_, h, t)         -> [h; t]
  | IHead (_, c)            -> [c]
  | ITail (_, c)            -> [c]
  | IAdtAlloc (_, _, args)  -> args
  | ITagGet (_, c)          -> [c]
  | IFieldGet (_, c, _)     -> [c]
  | IFieldSet (c, _, v)     -> [c; v]
  | IRegionEnter _          -> []
  | IRegionExit (_, None, _)   -> []
  | IRegionExit (_, Some r, _) -> [r]
  | IClosureMake (_, _, caps) -> caps
  | IApply (_, c, args)       -> c :: args

(* Structural operand map over one instruction: [def] is applied to the
   destination vreg (if any), [use] to every read operand. Non-vreg
   fields (aids, ints, pool tags, opcodes, callee names, types) are
   untouched. IRegionExit's [ret] slot is classified as a use, matching
   [instr_uses]/[instr_def] (it is read, and also rewritten in place at
   runtime, but no pass tracks it as a def). The def/use split exists
   for copy_prop, which must NOT rewrite defs (the dest may still be a
   key in its pre-update copy map); every other caller substitutes the
   same function in both positions via [map_instr_vregs]. Per-caller
   filtering (reserved-slot skips etc.) lives in the callbacks, not
   here — the walker is pure structure. *)
let map_instr_operands ~(def : vreg -> vreg) ~(use : vreg -> vreg)
    (i : instr) : instr =
  match i with
  | IConst (d, k)            -> IConst (def d, k)
  | ICopy (d, v)             -> ICopy (def d, use v)
  | ICommand _ | IMark _     -> i
  | IBinOp (d, op, a, b)     -> IBinOp (def d, op, use a, use b)
  | ICall (d_opt, f, args)   -> ICall (Option.map def d_opt, f, List.map use args)
  | IArrLitConst _           -> i
  | IArrLitDyn (id, temps)   -> IArrLitDyn (id, List.map use temps)
  | IArrGetStatic (d, id, k) -> IArrGetStatic (def d, id, k)
  | IArrGet (d, id, idx)     -> IArrGet (def d, id, use idx)
  | IArrSetStatic (id, k, v) -> IArrSetStatic (id, k, use v)
  | IArrSet (id, idx, v)     -> IArrSet (id, use idx, use v)
  | IArrayConst (d, n, k)   -> IArrayConst (def d, n, k)
  | IArrayMake (d, n, x)    -> IArrayMake (def d, use n, use x)
  | IArrayGet (d, a, i)     -> IArrayGet (def d, use a, use i)
  | IArraySet (a, i, v)     -> IArraySet (use a, use i, use v)
  | IArrayLen (d, a)        -> IArrayLen (def d, use a)
  | IString (d, op)         -> IString (Option.map def d, Str_op.map_vregs use op)
  | IArrayLit (d, ks, vs)   ->
      IArrayLit (def d, ks, List.map (fun (i, v) -> (i, use v)) vs)
  | ICons (d, h, t)          -> ICons (def d, use h, use t)
  | IHead (d, c)             -> IHead (def d, use c)
  | ITail (d, c)             -> ITail (def d, use c)
  | IAdtAlloc (d, tag, args) -> IAdtAlloc (def d, tag, List.map use args)
  | ITagGet (d, c)           -> ITagGet (def d, use c)
  | IFieldGet (d, c, k)      -> IFieldGet (def d, use c, k)
  | IFieldSet (c, k, v)      -> IFieldSet (use c, k, use v)
  | IRegionEnter _           -> i
  | IRegionExit (_, None, _) -> i
  | IRegionExit (k, Some r, ty) -> IRegionExit (k, Some (use r), ty)
  | IClosureMake (d, fname, caps) -> IClosureMake (def d, fname, List.map use caps)
  | IApply (d_opt, cl, args) ->
      IApply (Option.map def d_opt, use cl, List.map use args)

(* The common single-substitution case: apply [f] to every vreg operand,
   def and use alike. This is the canonical walker for passes that
   rename/rewrite vregs wholesale (inline, unroll, regalloc,
   monomorphize) — their per-vreg functions do their own filtering. *)
let map_instr_vregs (f : vreg -> vreg) (i : instr) : instr =
  map_instr_operands ~def:f ~use:f i

(* Vreg map over a terminator's operands ([term_uses] positions).
   Labels are untouched. Two passes keep bespoke terminator rewriters
   and must NOT be collapsed onto this: inline.ml (label mapping +
   TRet→TJump kont redirection) and monomorphize.ml (TTail self-target
   rename + array-arg dropping). *)
let map_term_vregs (f : vreg -> vreg) (t : terminator) : terminator =
  match t with
  | TRet | TJump _ | TUnreachable -> t
  | TBranch (c, lt, le, lj) -> TBranch (f c, lt, le, lj)
  | TTail (fn, args) -> TTail (fn, List.map f args)

(* ---- shared pass utilities ---- *)

(* Strict parameter-slot parse: "param_" + non-empty all-digit suffix
   yields [Some index]; anything else ("param_x", "param_", a bare
   prefix match) yields [None]. Single source of truth for the
   calling-convention name check — [is_reserved] below, codegen_cfg's
   [is_reserved_slot], inline's argument substitution, and
   monomorphize's param renumbering all route through it. *)
let param_index (v : vreg) : int option =
  let n = String.length v in
  if n > 6 && String.starts_with ~prefix:"param_" v then
    let suf = String.sub v 6 (n - 6) in
    if String.for_all (function '0'..'9' -> true | _ -> false) suf
    then Some (int_of_string suf)
    else None
  else None

(* Reserved vregs are skipped by every optimization and by regalloc:
   they name fixed scoreboard slots that cross function (or pass)
   boundaries, so renaming/merging/deleting them would break the
   calling convention.
     - $ret         return slot, written by every function on exit
     - $arr_result  macro-getter scratch slot
     - $ref_*       user refs + strength-reduction carriers; SR's
                    preheader temps live outside the blocks regalloc
                    walks, so the whole prefix must stay identity-mapped
     - param_<N>    call parameters (digit suffix required: a user vreg
                    like "param_x" is NOT reserved)
   Two passes deliberately do NOT use this predicate:
     - unroll.ml treats every "param_"-prefixed name as reserved (no
       digit check) — its clones must never rename anything that even
       looks like a parameter carrier.
     - inline.ml *does* rewrite param_N (to the caller's argument) and
       only pins $ret/$arr_result/$ref_*; see
       [Inline.make_rewriter]. *)
let is_reserved (n : vreg) : bool =
  n = "$ret" || n = "$arr_result" ||
  String.starts_with ~prefix:"$ref_" n ||
  param_index n <> None

(* A block is reachable iff it is the entry block or has at least one
   predecessor. This is load-bearing, not cosmetic: after full unrolling,
   unroll.ml leaves the original body block in [cfg.blocks] with a stale
   self-[TTail] terminator and empty [preds]. Any pass that scans
   terminators (codegen emission, main.ml's has_self_tail → checkpoints,
   cost estimation) MUST filter through this predicate, or the stale
   TTail is mistaken for a live self-loop. *)
let block_is_reachable (cfg : cfg_func) (b : block) : bool =
  b.label = cfg.entry || b.preds <> []

(* Rebuild every block's [preds] from the terminators: clear them all,
   then one scan adds each block's label to each successor's preds.
   Shared by cfg_build's finalization and the inliner's post-splice
   recompute (which, unlike finalization, does no instr reversal). *)
let populate_preds (blocks : block array) : unit =
  Array.iter (fun b -> b.preds <- []) blocks;
  Array.iter (fun (b : block) ->
    List.iter (fun (s : label) ->
      let succ = blocks.(s) in
      if not (List.mem b.label succ.preds) then
        succ.preds <- b.label :: succ.preds
    ) (succs b.term)
  ) blocks

(* Reverse postorder from [cfg.entry], following [succs]. The merge label
   on a [TBranch] is NOT a successor edge of the branch block itself (it's
   reached via the then/else arms' own terminators), so DFS naturally
   linearizes branch structure then-side, else-side, merge-side. Blocks
   unreachable from entry (e.g. unroll's stale body block) do not appear. *)
let reverse_postorder (cfg : cfg_func) : label list =
  let n = Array.length cfg.blocks in
  let visited = Array.make n false in
  let post = ref [] in
  let rec dfs (l : label) : unit =
    if l >= 0 && l < n && not visited.(l) then begin
      visited.(l) <- true;
      List.iter dfs (succs cfg.blocks.(l).term);
      post := l :: !post
    end
  in
  dfs cfg.entry;
  (* prepending each node after its successors yields postorder
     accumulated in reverse — exactly RPO *)
  !post

(* ---- debug dump ---- *)

let string_of_binop op =
  let open Ast in
  match op with
  | Add -> "+" | Sub -> "-" | Mult -> "*" | Div -> "/" | Mod -> "%"
  | FAdd -> "+f" | FSub -> "-f" | FMult -> "*f" | FDiv -> "/f"
  | Eq -> "=" | Neq -> "!=" | Lt -> "<" | Gt -> ">" | Leq -> "<=" | Geq -> ">="
  | And -> "&&" | Or -> "||"

let string_of_instr (i : instr) : string =
  match i with
  | IConst (d, k) -> Printf.sprintf "%s := %d" d k
  | ICopy (d, v) -> Printf.sprintf "%s := %s" d v
  | ICommand s -> Printf.sprintf "cmd \"%s\"" s
  | IMark l -> "mark " ^ Srcloc.to_string l
  | IBinOp (d, op, a, b) ->
      Printf.sprintf "%s := %s %s %s" d a (string_of_binop op) b
  | ICall (Some d, f, args) ->
      Printf.sprintf "%s := call %s(%s)" d f (String.concat ", " args)
  | ICall (None, f, args) ->
      Printf.sprintf "call %s(%s)" f (String.concat ", " args)
  | IArrLitConst (id, ints) ->
      Printf.sprintf "%s := [|%s|]" id
        (String.concat "; " (List.map string_of_int ints))
  | IArrLitDyn (id, temps) ->
      Printf.sprintf "%s := [|%s|]" id (String.concat "; " temps)
  | IArrGetStatic (d, id, k) -> Printf.sprintf "%s := %s[%d]" d id k
  | IArrGet (d, id, idx) -> Printf.sprintf "%s := %s[%s]" d id idx
  | IArrSetStatic (id, k, v) -> Printf.sprintf "%s[%d] := %s" id k v
  | IArrSet (id, idx, v) -> Printf.sprintf "%s[%s] := %s" id idx v
  | IArrayConst (d, n, k) -> Printf.sprintf "%s := array_const %d %d" d n k
  | IArrayMake (d, n, x)  -> Printf.sprintf "%s := array_make %s %s" d n x
  | IArrayGet (d, a, i)   -> Printf.sprintf "%s := %s.(%s)" d a i
  | IArraySet (a, i, v)   -> Printf.sprintf "%s.(%s) <- %s" a i v
  | IArrayLen (d, a)      -> Printf.sprintf "%s := array_length %s" d a
  | IString (None, op)    -> Str_op.to_string op
  | IString (Some d, op)  -> Printf.sprintf "%s := %s" d (Str_op.to_string op)
  | IArrayLit (d, ks, vs) ->
      Printf.sprintf "%s := array [|%s|]" d
        (String.concat "; " (List.mapi (fun i k ->
           match List.assoc_opt i vs with
           | Some v -> v
           | None -> string_of_int k) ks))
  | ICons (d, h, t) -> Printf.sprintf "%s := cons(%s, %s)" d h t
  | IHead (d, c)    -> Printf.sprintf "%s := head(%s)" d c
  | ITail (d, c)    -> Printf.sprintf "%s := tail(%s)" d c
  | IAdtAlloc (d, tag, args) ->
      Printf.sprintf "%s := adt_alloc(tag=%d%s)" d tag
        (String.concat "" (List.map (fun a -> ", " ^ a) args))
  | ITagGet (d, c)      -> Printf.sprintf "%s := tag(%s)" d c
  | IFieldGet (d, c, k) -> Printf.sprintf "%s := %s.f%d" d c k
  | IFieldSet (c, k, v) -> Printf.sprintf "%s.f%d <- %s" c k v
  | IRegionEnter k  -> Printf.sprintf "region_enter[%d]" k
  | IRegionExit (k, None, _) -> Printf.sprintf "region_exit[%d] ()" k
  | IRegionExit (k, Some r, _) -> Printf.sprintf "region_exit[%d] %s" k r
  | IClosureMake (d, fname, caps) ->
      Printf.sprintf "%s := closure(%s%s)" d fname
        (String.concat "" (List.map (fun c -> ", " ^ c) caps))
  | IApply (Some d, c, args) ->
      Printf.sprintf "%s := apply %s(%s)" d c (String.concat ", " args)
  | IApply (None, c, args) ->
      Printf.sprintf "apply %s(%s)" c (String.concat ", " args)

let string_of_term (t : terminator) : string =
  match t with
  | TRet -> "ret"
  | TJump l -> Printf.sprintf "jump L%d" l
  | TBranch (c, lt, le, lj) ->
      Printf.sprintf "branch %s ? L%d : L%d (join L%d)" c lt le lj
  | TTail (f, args) ->
      Printf.sprintf "tail %s(%s)" f (String.concat ", " args)
  | TUnreachable -> "unreachable"

let string_of_guards (gs : (vreg * polarity) list) : string =
  if gs = [] then ""
  else
    "  guards: [" ^
    String.concat ", "
      (List.map (fun (v, p) ->
         v ^ (match p with Pos -> "=1" | Neg -> "=0")) gs)
    ^ "]"

let dump_block (buf : Buffer.t) (b : block) : unit =
  Buffer.add_string buf (Printf.sprintf "L%d:" b.label);
  if b.guards <> [] then
    Buffer.add_string buf (string_of_guards b.guards);
  Buffer.add_char buf '\n';
  if b.preds <> [] then begin
    Buffer.add_string buf "  preds: ";
    Buffer.add_string buf
      (String.concat ", " (List.map (fun l -> Printf.sprintf "L%d" l) b.preds));
    Buffer.add_char buf '\n'
  end;
  List.iter (fun i ->
    Buffer.add_string buf "  ";
    Buffer.add_string buf (string_of_instr i);
    Buffer.add_char buf '\n') b.instrs;
  Buffer.add_string buf "  ";
  Buffer.add_string buf (string_of_term b.term);
  Buffer.add_char buf '\n'

let dump_func (f : cfg_func) : string =
  let buf = Buffer.create 256 in
  Buffer.add_string buf
    (Printf.sprintf "fun %s (entry=L%d, slots=%d) {\n" f.fname f.entry f.slot_count);
  Array.iter (dump_block buf) f.blocks;
  Buffer.add_string buf "}\n";
  Buffer.contents buf
