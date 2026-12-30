(* knormal.ml *)
open Ast


type kexpr =
  | KUnit
  | KInt of int
  | KVar of string
  | KStr of string
  | KCommand of string
  (* MCAML_DEBUG_INFO only: source position of the code that follows.
     No runtime effect; lowers to Cfg.IMark. Always sits in the first
     slot of a KSeq. *)
  | KMark of Srcloc.t
  | KBinOp of binop * string * string
  | KLet of string * kexpr * kexpr
  | KIf of string * kexpr * kexpr
  | KSeq of kexpr * kexpr
  | KCall of string * string list
  | KLoop of string * string list
  (* --- array / matrix primitives (Milestone 1) --- *)
  (* KArrLitConst(id, [1;2;3]) — allocate storage id with a constant int list *)
  | KArrLitConst of string * int list
  (* KArrLitDyn(id, [t1; t2; t3]) — allocate storage id and initialize from scoreboard temps *)
  | KArrLitDyn of string * string list
  (* KArrGetStatic(dest_score, id, k) — dest = storage[id][k], k compile-time *)
  | KArrGetStatic of string * string * int
  (* KArrGet(dest_score, id, idx_score) — dest = storage[id][idx], idx runtime *)
  | KArrGet of string * string * string
  (* KArrSetStatic(id, k, val_temp) — storage[id][k] := val, k compile-time *)
  | KArrSetStatic of string * int * string
  (* KArrSet(id, idx_temp, val_temp) — storage[id][idx] := val, idx runtime *)
  | KArrSet of string * string * string
  (* --- arrays (heap values: one handle, elements in an objpool cell) --- *)
  (* KArrayConst(d, n, k) — d := a new array of n copies of the constant k *)
  | KArrayConst of string * int * int
  (* KArrayMake(d, n, x) *)
  | KArrayMake of string * string * string
  (* KArrayGet(d, a, i) *)
  | KArrayGet of string * string * string
  (* KArraySet(a, i, x) *)
  | KArraySet of string * string * string
  | KArrayLen of string * string
  (* --- strings: str_op.ml. No destination: run for its effect. --- *)
  | KString of string option * Str_op.t
  (* --- Phase B cons-list primitives --- *)
  (* KCons(d, h_vreg, t_vreg) — d := cons(h, t); objpool append. *)
  | KCons of string * string * string
  (* KHead(d, c_vreg) — d := head(c) *)
  | KHead of string * string
  (* KTail(d, c_vreg) — d := tail(c) *)
  | KTail of string * string
  (* --- Phase C region primitives --- *)
  (* KRegion(body, ret_typ, dest) — lexical arena bracket. cfg_build
     wraps [body] with IRegionEnter/IRegionExit, threading [ret_typ]
     through to the exit op so codegen_cfg picks the right deep-copy
     walker (none for TInt/TBool/TUnit, TList TInt's stash+rebuild
     walker for cons lists). [dest] captures the ambient let-binder
     the region's result flows into — it's needed by the heap-return
     exit path because KSeq's lowering passes [~dest:None] for the
     first argument, which would otherwise erase the destination the
     walker needs to rewrite after truncation. [ret_typ] is filled
     from the shared [typ ref] typing.ml wrote. *)
  | KRegion of kexpr * typ * string option
  (* --- Phase D ADT primitives (D5) --- *)
  (* KAdtAlloc(d, tag, fields) — d := handle of a fresh objpool cell
     {tag: <tag>, f0: fields[0], f1: fields[1], ...}. The tag is a
     codegen-time constant (D3 decl-order ctor index), so it rides
     inside the append literal — 3 + <#fields> commands, no separate
     tag write (the D4 ICons precedent). Nullary ctors allocate a
     bare {tag: k} cell uniformly (§13.5): 3 cmds per mention, and
     tag reads stay uniform across every ctor of every type. *)
  | KAdtAlloc of string * int * string list
  (* KTagGet(d, c) — d := objpool cells[c].tag, via the obj_tag macro
     getter (3 cmds, hidden $arr_result write like IArrGet). *)
  | KTagGet of string * string
  (* KFieldGet(d, c, k) — d := objpool cells[c].f<k>, via the per-index
     obj_f<k> macro getter (3 cmds, hidden $arr_result write). *)
  | KFieldGet of string * string * int
  (* --- Phase F closure primitives (F2 completion) ---
     A closure value must lower uniformly at knormal time, before F3's
     whole-program escape analysis has run to decide Known vs Escaping
     (see cfg.ml's IClosureMake/IApply doc comment for the full
     rationale). *)
  (* KClosureMake(d, lam_fname, captures) — d := make_closure(lam_fname,
     captures). Not an eager allocation; see IClosureMake. *)
  | KClosureMake of string * string * string list
  (* KApply(d, closure_temp, args) — d := (closure_temp)(args), a call
     through a runtime closure value. Only ever emitted when the callee
     is a closure_env-tracked local (never a global function name). [d]
     is optional (mirrors IApply / Cfg's dest-optional convention,
     unlike KCall's implicit "$ret" idiom) because the apply itself may
     have effects and must run regardless of whether its result is
     used. *)
  | KApply of string option * string * string list

let counter = ref 0
let new_temp () = incr counter; Printf.sprintf "$t%d" !counter

(* Global counter for array storage IDs. Reset is optional; we use a fresh
   id for every array literal encountered, across all functions in the program. *)
let arr_counter = ref 0
let new_arr_id () = incr arr_counter; Printf.sprintf "arr%d" !arr_counter

(* Helper for coords *)
let str_of_coord p =
  match p with Abs f -> string_of_float f | Rel None -> "~" | Rel (Some f) -> "~" ^ string_of_float f | Local None -> "^" | Local (Some f) -> "^" ^ string_of_float f

(* Names known to hold a closure handle: TFun parameters, seeded by
   [normalize_fun], and locals [value_is_closure] recognizes. A closure is
   one scalar int; a call through it is a [KApply]. Any other local that
   is called is lowered the same way (the App arm), so this only has to
   be right, not complete. *)
let closure_env : (string, unit) Hashtbl.t = Hashtbl.create 8

(* Refs known to hold a closure handle (§13.12 decision-8 follow-up):
   a ref whose initializer or any `:=` RHS is a Closure literal or a
   call to a TFun-returning function. Seeded by [seed_ref_env]'s
   whole-program prepass (order-independent, like ref_env itself) so a
   later `let g = !r in g(x)` can seed closure_env for g. NOT cleared
   per-definition — ref slots persist across defs (for_lift helpers
   reference enclosing refs by slot name). *)
let closure_ref_env : (string, unit) Hashtbl.t = Hashtbl.create 8

(* Does registered top-level function [f] return a closure? Drives the
   HOF-factory Let seeding below. zonk_default is destructive on
   unbound tvars, but by the time knormal runs, main.ml's zonk_program
   pass has already defaulted every residual tvar in every signature —
   this call is effectively read-only. *)
let returns_closure (f : string) : bool =
  match Hashtbl.find_opt Typing.fun_sigs f with
  | Some (_, ret) ->
      (match Typing.zonk_default ret with TFun _ -> true | _ -> false)
  | None -> false

(* Is the VALUE of this expression a closure handle, judged from what
   knormal can see without a per-variable type environment (§13.12
   decision-8 follow-up)? Closure literals, tracked locals, calls to
   TFun-returning functions, derefs of closure-holding refs, and any
   let/seq/if whose value position(s) qualify — the let/seq chain case
   is what partial_app's desugar produces (`let t = a in fun p -> ...`).
   Env lookups (closure_env / closure_ref_env) are populated for the
   function being normalized, so this is meaningful during normalize;
   called from the seed prepass (before any normalize) it degrades to
   the purely syntactic arms, which is all the prepass needs. *)
let rec value_is_closure (e : expr) : bool =
  match e with
  | Closure _ -> true
  | Var v -> Hashtbl.mem closure_env v
  | App (f, _) -> returns_closure f
  | Deref (Var r) -> Hashtbl.mem closure_ref_env r
  | Let (_, _, b) | Seq (_, b) -> value_is_closure b
  | If (_, a, b) -> value_is_closure a && value_is_closure b
  | Loc (_, e) -> value_is_closure e
  | _ -> false

(* Compile-time environment mapping user-level binder names to array storage IDs.
   Arrays are NOT first-class runtime values in Milestone 1: a `let a = [|..|]`
   binds `a` at compile time to a storage id like "arr3". Cleared at entry to
   `normalize` so each top-level function starts fresh. *)
let arr_env : (string, string) Hashtbl.t = Hashtbl.create 16

(* Dimension info for array-bound names. For a 1D array of length n we store
   (n, None); for a matrix of shape (rows, cols) we store (rows, Some cols).
   The column count is needed by m.(i).(j) to compute the flat index. *)
let arr_dims : (string, int * int option) Hashtbl.t = Hashtbl.create 16

(* Phase G: globals (top-level `let name = [| ... |]` array literals).
   Distinct from [arr_env] because globals persist across functions:
   they're populated once by the synthesized __globals_init.mcfunction
   at datapack load time, and every function that references a global
   val name reads from the same stable aid `__g_<name>`. [normalize]
   and [normalize_fun] CLEAR arr_env/arr_dims per function but re-seed
   from these tables so the lookup in the App / Index1 arms
   finds globals alongside per-function locals. *)
let global_arr_env : (string, string) Hashtbl.t = Hashtbl.create 4
let global_arr_dims : (string, int * int option) Hashtbl.t = Hashtbl.create 4

(* Called by main.ml before Phase 1 starts, once per top-level val
   holding an array literal. Idempotent for the same (name, aid, len)
   triple. Rows-only for v1 (1D arrays). *)
let register_global_array (name : string) (aid : string) (length : int) : unit =
  Hashtbl.replace global_arr_env name aid;
  Hashtbl.replace global_arr_dims name (length, None)

let reseed_globals () : unit =
  Hashtbl.iter (fun n a -> Hashtbl.replace arr_env n a) global_arr_env;
  Hashtbl.iter (fun n d -> Hashtbl.replace arr_dims n d) global_arr_dims

(* Compile-time environment mapping user-level ref binder names to stable
   reserved slot names like "$ref_<alpha_name>". Persisted across top-level
   normalize calls so that a for-loop helper synthesized by for_lift can
   resolve refs defined in its enclosing function by the same stable slot
   name. Alpha-renaming guarantees names are globally unique. *)
let ref_env : (string, string) Hashtbl.t = Hashtbl.create 16

(* Pre-seed ref_env with every `let x = ref e in ...` binder in the whole
   post-for_lift program, before any def is normalized. Fixes the
   nested-for ordering bug: for_lift appends a For body's helpers BEFORE
   the helper that contains them (`d1 @ d2 @ d3 @ [helper]`), so an inner
   loop's helper is normalized before the outer helper whose body binds
   the ref — the per-arm registration at normalize time comes too late
   for that lookup. Slot names are "$ref_" ^ alpha-renamed binder, so
   registration order can't change what any lookup resolves to; for every
   program that already compiled, this is a no-op superset. *)
let rec seed_refs_expr (e : expr) : unit =
  match e with
  | Let (x, Loc (_, (Ref _ as e1)), e2) -> seed_refs_expr (Let (x, e1, e2))
  | Loc (_, e) -> seed_refs_expr e
  | Let (x, Ref e1, e2) ->
      Hashtbl.replace ref_env x ("$ref_" ^ x);
      (* value_is_closure's env-lookup arms are empty at prepass time;
         the syntactic arms (Closure literal, TFun-returning call,
         let/seq/if chains over those) are what matters here. *)
      if value_is_closure e1 then Hashtbl.replace closure_ref_env x ();
      seed_refs_expr e1; seed_refs_expr e2
  (* `r := <closure-producing expr>` also marks r closure-holding, so
     assignment order relative to the deref-then-call site (including
     across for_lift helper boundaries) can't matter. *)
  | RefSet (Var r, v) when value_is_closure v ->
      Hashtbl.replace closure_ref_env r ();
      seed_refs_expr v
  | Int _ | Float _ | Bool _ | Char _ | Str _ | Var _ | Selector _ | Coord _
  | Command _ | Unit | Nil -> ()
  | BinOp (_, a, b) | Let (_, a, b) | Seq (a, b) | Cons (a, b)
  | RefSet (a, b) | Index1 (a, b) | When (a, b) ->
      seed_refs_expr a; seed_refs_expr b
  | If (a, b, c) | IndexSet1 (a, b, c)
  | For (_, a, b, c) ->
      seed_refs_expr a; seed_refs_expr b; seed_refs_expr c
  | App (_, es) | Array es | Tuple es | Closure (_, es) ->
      List.iter seed_refs_expr es
  | Ref e1 | Deref e1 | Region (_, e1) | Field (e1, _) | Lambda (_, e1) ->
      seed_refs_expr e1
  | Match (scrut, arms) ->
      seed_refs_expr scrut;
      List.iter (fun (_, body) -> seed_refs_expr body) arms
  | Record fields ->
      List.iter (fun (_, fe) -> seed_refs_expr fe) fields
  | LetFun _ | LetAnd _ | Annot _ | Sugar _ | Apply _ ->
      ()   (* gone since erase / for_lift / desugar *)

let seed_ref_env (program : Ast.program) : unit =
  List.iter (function
    | Ast.Fun (_, _, _, body) -> seed_refs_expr body
    | Ast.Val (_, e) -> seed_refs_expr e
    | Ast.TypeDecl _ | Ast.RecordDecl _ | Ast.TypeAlias _ | Ast.TypeRec _
    | Ast.Do _ -> ()) program

(* Is every element of this expression list a constant Int? *)
let rec all_ints (es : expr list) : int list option =
  match es with
  | [] -> Some []
  | Int k :: rest ->
      (match all_ints rest with
       | Some ks -> Some (k :: ks)
       | None -> None)
  | _ -> None

(* ---- shared arm shapes ----

   The [normalize_to] match below repeats a handful of lowering shapes.
   Each helper here is one shape, extracted verbatim from the arms that
   used it. All of them (and the [and]-helpers after [normalize_to])
   preserve the exact order of [new_temp] calls the original arms made —
   $tN numbering is part of byte-identical output. *)

(* Leaf-value shape: bind an already-computed value into the ambient
   dest, or emit nothing when the result is discarded. *)
let bind_or_unit (dest : string option) (kv : kexpr) : kexpr =
  match dest with Some d -> KLet (d, kv, KUnit) | None -> KUnit

(* Allocation shape (Closure/Tuple/ctor App/Record): chain the element
   computations [ks], then allocate via [mk] into the dest. With no
   ambient dest the allocation is dropped (pure expression; regions
   reclaim) but the element computations still run for their effects,
   mirroring the Cons arm. *)
let seq_alloc (dest : string option) (ks : kexpr list)
    (mk : string -> kexpr) : kexpr =
  let seq body = List.fold_right (fun k acc -> KSeq (k, acc)) ks body in
  match dest with
  | None -> seq KUnit
  | Some d -> seq (KLet (d, KUnit, mk d))

(* The name of an array literal or `arr[...]` / `mat[...]` parameter. *)
let static_array (e : expr) : string option =
  match strip_loc e with
  | Var a when Hashtbl.mem arr_env a -> Some a
  | _ -> None

(* `m.(i)` for a matrix m: the first half of `m.(i).(j)`. *)
let matrix_row (e : expr) : (expr * expr) option =
  match strip_loc e with
  | Index1 (m, i) ->
      (match Option.map (Hashtbl.find_opt arr_dims) (static_array m) with
       | Some (Some (_, Some _)) -> Some (strip_loc m, i)
       | _ -> None)
  | _ -> None

(* Longest `Array.make n k` written out as one literal cell. *)
let max_literal_array = 4096

(* Static indexing: resolve the base
   expression to its user-level name and compile-time storage id. [tag]
   is the source-level form of the access (`a.(i)`, `m.(i).(j) <- v`, …),
   used as the error-message prefix. *)
let resolve_arr_base (tag : string) (base : expr) : string * string =
  at_expr base @@ fun () ->
  let name = match base with
    | Var n -> n
    | _ ->
        failwith
          (Printf.sprintf
             "%s: only a named array can be indexed — bind the array \
              with `let a = [| ... |] in ...` (or take it as an array \
              parameter) and index that name" tag)
  in
  let id =
    try Hashtbl.find arr_env name
    with Not_found ->
      let u = Srcloc.user_var name in
      failwith
        (Printf.sprintf
           "%s: '%s' does not name an array literal or array parameter \
            — arrays are compile-time storage, so they cannot be \
            aliased (`let b = a`) or chosen at run time (`if ... then a \
            else b`); index the original array directly" tag u)
  in
  (name, id)

(* Matrix shape (m.(i).(j)): column count for flat-index math. *)
let matrix_cols (tag : string) (name : string) : int =
  match Hashtbl.find_opt arr_dims name with
  | Some (_, Some c) -> c
  | _ ->
      failwith
        (Printf.sprintf "internal error: %s: '%s' has no matrix shape" tag
           (Srcloc.user_var name))

(* Unit-typed store shape (a.(i) <- v): the write
   is the whole result; a provided ambient dest is still bound to
   unit (=0) after the write runs. *)
let set_result (dest : string option) (assign : kexpr) : kexpr =
  match dest with
  | None -> assign
  | Some d -> KSeq (assign, KLet (d, KInt 0, KUnit))

(* Record shape (Record literal / PRecord match column): map any one
   field name to its owner's decl-order field list. Callers keep their
   own empty-fields failwith — the two error strings differ. *)
let record_decl_of_field (f0 : string) =
  let (owner, _, _) = Hashtbl.find Typing.record_fields f0 in
  snd (Hashtbl.find Typing.record_decls owner)

(* Normalize an expression, writing the result to 'dest' if provided *)
(* Last source line a KMark was emitted for (MCAML_DEBUG_INFO only);
   reset per function. *)
let last_mark : Srcloc.t option ref = ref None

(* Shapes the let-rhs arms of [normalize_to] cannot lower. *)
let check_let_rhs (x : string) (rhs : expr) : unit =
  match rhs with
  | Array elems ->
      (* A matrix's rows must be literals: a named array used as an
         element is compile-time storage, not a value that can be
         copied into another literal. *)
      List.iter (fun e -> match strip_loc e with
        | Var n when Hashtbl.mem arr_env n ->
            at_expr e (fun () -> failwith
              (Printf.sprintf
                 "array literal element '%s' is itself an array: write \
                  every row of a matrix literal as an array literal \
                  `[| ... |]` — a named array cannot be used as a row"
                 (Srcloc.user_var n)))
        | _ -> ()) elems
  | _ -> ()

let region_depth = ref 0

let rec normalize_to (dest : string option) (e : expr) : kexpr =
  match e with
  (* The let-rhs shapes the arms below dispatch on must be seen through
     their parser Loc wrapper. Errors about the rhs itself are raised
     here, at its own position; the arms' other errors come from
     subexpressions, which carry theirs. *)
  | Let (x, Loc (l, (Ref _ | Array _ as e1)), e2) ->
      Srcloc.with_loc l (fun () -> check_let_rhs x e1);
      normalize_to dest (Let (x, e1, e2))
  | Loc (l, e) ->
      Srcloc.with_loc l (fun () ->
        (* Debug builds: one marker per new source line, in lowering
           order (consecutive locations on the same line share one). *)
        let mark =
          Srcloc.debug_info
          && (match !last_mark with
              | Some m -> m.Srcloc.line <> l.Srcloc.line
                          || m.Srcloc.file <> l.Srcloc.file
              | None -> true)
        in
        if mark then last_mark := Some l;
        let k = normalize_to dest e in
        if mark then KSeq (KMark l, k) else k)
  | Float f ->
      (* Phase N / N4: Q16.16 encoding. The literal x compiles to
         round(x * 65536) as an int. §12.2: Q16.16 range is
         [-32768, 32768), which after scaling fits exactly in int32.
         Compile-time reject out-of-range literals (silent clamp
         would hide a user error on a value they typed by hand). *)
      let scaled = Float.round (f *. 65536.0) in
      if scaled < -2147483648.0 || scaled > 2147483647.0 then
        failwith
          (Printf.sprintf
             "float literal %g is out of range: floats are Q16.16 \
              fixed point and must lie in [-32768, 32768)"
             f);
      let i = int_of_float scaled in
      bind_or_unit dest (KInt i)
  | Int i ->
      bind_or_unit dest (KInt i)

  | Char _ -> failwith "internal error: a char survived erase"
  | Str s -> bind_or_unit dest (KInt (Str_op.literal s))
  | App (f, args) when Builtins.(is_format f || arity f <> None
                                 || f = "String.differ") ->
      string_op dest f args

  | Bool b ->
      let i = if b then 1 else 0 in
      bind_or_unit dest (KInt i)

  | Var x when Typing.is_constructor x ->
      (* Phase D / D5: a bare nullary ctor (`Point`) parses as Var.
         Allocate-uniformly (§13.5): a bare {tag: k} cell, 3 cmds.
         Typing already rejected bare mentions of non-nullary ctors,
         but check defensively — a silent zero-field cell for `Circle`
         would corrupt every downstream field read. *)
      let (_, fields, tag) = Hashtbl.find Typing.ctor_info x in
      if fields <> [] then
        failwith ("internal error: constructor " ^ x
                  ^ " used without its arguments survived typing");
      (match dest with
       | Some d -> KLet(d, KUnit, KAdtAlloc(d, tag, []))
       | None -> KUnit)

  | Var x when Hashtbl.mem arr_env x ->
      Srcloc.at_name x @@ fun () ->
      failwith (Printf.sprintf
        "the array literal '%s' is compile-time storage, not a value: it \
         can be indexed or passed to an `arr[...]` parameter, but not \
         aliased, returned, stored or chosen by an `if`. Build the array \
         with Array.make n x for that"
        (Srcloc.user_var x))

  | Var x ->
      bind_or_unit dest (KVar x)

  | Selector s ->
      bind_or_unit dest (KStr s)

  | Coord(x, y, z) ->
      let s = Printf.sprintf "%s %s %s" (str_of_coord x) (str_of_coord y) (str_of_coord z) in
      bind_or_unit dest (KStr s)

  | Command c -> KCommand c (* Commands never return values *)

  | BinOp (op, e1, e2) ->
      let t1 = new_temp () in 
      let t2 = new_temp () in
      let op_instr = match dest with
        | Some d -> KLet(d, KBinOp(op, t1, t2), KUnit)
        | None -> KUnit 
      in
      normalize_to (Some t1) e1 |> fun k1 ->
      KLet(t1, KUnit, (* Dummy let to sequence k1 *)
        KSeq(k1, 
          normalize_to (Some t2) e2 |> fun k2 ->
          KSeq(k2, op_instr)
        )
      )

  | Unit ->
      bind_or_unit dest (KInt 0)

  | Let (x, Ref e1, e2) ->
      (* Allocate a stable ref slot for x. The slot name uses the alpha-
         renamed binder so it is globally unique across the program. *)
      let slot = "$ref_" ^ x in
      Hashtbl.replace ref_env x slot;
      let k1 = normalize_to (Some slot) e1 in
      let k2 = normalize_to dest e2 in
      KSeq(k1, k2)

  | Ref _ ->
      failwith
        "a ref cell must be bound to a name before it is used: write \
         `let r = ref e in ...`"

  (* Phase F (F2 completion), generalized by the §13.12 decision-8
     follow-up: let-binding anything knormal can prove closure-valued —
     a lambda literal, a call whose registered signature returns TFun
     (HOF factory), a deref of a ref the seed_ref_env prepass marked
     closure-holding, an alias of a tracked local, or a let/seq/if
     chain whose value position(s) qualify (partial_app's desugar
     produces exactly the let-chain shape). Seeds closure_env so a
     later `x(...)` lowers to KApply; closure_spec treats $ref_- and
     $ret-rooted apply operands as unresolvable, so unspecializable
     cases route through F5's apply-dispatch runtime. *)
  | Let (x, e1, e2) when value_is_closure e1 ->
      Hashtbl.replace closure_env x ();
      let k1 = normalize_to (Some x) e1 in
      let k2 = normalize_to dest e2 in
      KSeq (k1, k2)

  | Deref (Var r) ->
      Srcloc.at_name r @@ fun () ->
      let slot =
        try Hashtbl.find ref_env r
        with Not_found ->
          failwith
            (Printf.sprintf
               "!%s: '%s' is not bound by `let %s = ref ... in`; `!` \
                reads a ref cell through the name it was bound to"
               (Srcloc.user_var r) (Srcloc.user_var r) (Srcloc.user_var r))
      in
      bind_or_unit dest (KVar slot)

  | Deref e ->
      at_expr e @@ fun () ->
      failwith
        "`!` can only be applied to a name bound by `let r = ref ... in` \
         — bind the ref cell first and write `!r`"

  | RefSet (Var r, v) ->
      let slot =
        try Hashtbl.find ref_env r
        with Not_found ->
          Srcloc.at_name r @@ fun () ->
          failwith
            (Printf.sprintf
               "%s := ...: '%s' is not bound by `let %s = ref ... in`; \
                `:=` writes a ref cell through the name it was bound to"
               (Srcloc.user_var r) (Srcloc.user_var r) (Srcloc.user_var r))
      in
      (* Compute v into the slot. Ignore ambient dest — RefSet is unit. *)
      normalize_to (Some slot) v

  | RefSet (r, _) ->
      at_expr r @@ fun () ->
      failwith
        "the left side of `:=` must be a name bound by `let r = ref ... \
         in` (or an array element `a.(i)`) — bind the ref cell first and \
         write `r := v`"

  | For _ ->
      failwith "internal error: `for` loop survived for_lift"

  | Let (x, Array elems, e2) ->
      (* Array-literal-bound-to-name: `let x = [| .. |] in e2`.
         x becomes a compile-time alias for a fresh storage id. No runtime
         scoreboard slot is allocated for x. *)
      let id = new_arr_id () in
      (* Nested row literals carry parser Loc wrappers; peel them so the
         shape tests below see the Array heads. *)
      let peel_arr e =
        match Ast.strip_loc e with Array _ as a -> a | _ -> e in
      let elems = List.map peel_arr elems in
      check_let_rhs x (Array elems);
      (* Detect matrix literal shape: outer Array of inner Arrays.
         Flatten row-major. 3D+ is unsupported. *)
      let is_matrix =
        match elems with
        | Array _ :: _ -> true
        | _ -> false
      in
      let init_kexpr =
        if is_matrix then begin
          (* Matrix literal: each element of `elems` must itself be Array _. *)
          let rows =
            List.map
              (fun row -> match row with
                 | Array row_elems ->
                     (* Reject 3D+: row elements must not themselves be Array. *)
                     List.iter
                       (fun el -> match Ast.strip_loc el with
                          | Array _ ->
                              failwith
                                "internal error: 3D array literal \
                                 survived typing"
                          | _ -> ())
                       row_elems;
                     row_elems
                 | _ ->
                     (* Mixed matrix/array rows: fall back to treating as 1D
                        by wrapping — but the plan says outer being Array of
                        Arrays is the matrix signal. If a non-Array sneaks in,
                        that's a type error upstream. *)
                     failwith
                       "internal error: matrix literal row is not an \
                        array literal (should be a type error)")
              elems
          in
          let n_rows = List.length rows in
          let n_cols = match rows with [] -> 0 | r :: _ -> List.length r in
          Hashtbl.replace arr_dims x (n_rows, Some n_cols);
          emit_arr_lit id (List.concat rows)
        end else begin
          let n = List.length elems in
          Hashtbl.replace arr_dims x (n, None);
          emit_arr_lit id elems
        end
      in
      Hashtbl.replace arr_env x id;
      let k_body = normalize_to dest e2 in
      (* Wrap init as a statement via a dummy KLet like the BinOp pattern. *)
      KLet(id, KUnit, KSeq(init_kexpr, k_body))

  | Let (x, e1, e2) ->
      (* 1. Compute e1 and write to x *)
      let k1 = normalize_to (Some x) e1 in
      (* 2. Compute e2 (writing to original dest) *)
      let k2 = normalize_to dest e2 in
      KSeq(k1, k2)

  | If (cond, e1, e2) ->
      let t = new_temp () in
      let k_cond = normalize_to (Some t) cond in
      (* Push 'dest' into the branches! *)
      let k_then = normalize_to dest e1 in
      let k_else = normalize_to dest e2 in
      KSeq(k_cond, KIf(t, k_then, k_else))

  | Seq (e1, e2) ->
      KSeq(normalize_to None e1, normalize_to dest e2)

  | Array _ ->
      (* Bare array literal used as an expression (not `let x = [|..|]`).
         Not supported in Milestone 1 — arrays aren't first-class. *)
      failwith
        "an array literal must be bound with let (`let a = [| ... |] \
         in ...`): arrays are compile-time storage, not values, so they \
         cannot be returned, passed inline or used inside an expression \
         — bind it first and pass or index the name"

  | Index1 (row, j) when matrix_row row <> None ->
      let (base, i) = Option.get (matrix_row row) in
      matrix_get dest base i j

  | IndexSet1 (row, j, v) when matrix_row row <> None ->
      let (base, i) = Option.get (matrix_row row) in
      matrix_set dest base i j v

  | Index1 (a, i) when static_array a = None ->
      let (temps, ks) = normalize_each [a; i] in
      seq_alloc dest ks (fun d ->
        KArrayGet (d, List.nth temps 0, List.nth temps 1))

  | IndexSet1 (a, i, v) when static_array a = None ->
      let (temps, ks) = normalize_each [a; i; v] in
      let store =
        KArraySet (List.nth temps 0, List.nth temps 1, List.nth temps 2) in
      set_result dest
        (List.fold_right (fun k acc -> KSeq (k, acc)) ks store)

  | Index1 (base, idx) ->
      let (_, id) = resolve_arr_base "a.(i)" base in
      (match dest with
       | None ->
           (* Pure read with discarded result — no-op. *)
           KUnit
       | Some d ->
           (match idx with
            | Int k -> KLet(d, KUnit, KArrGetStatic(d, id, k))
            | _ ->
                let t_idx = new_temp () in
                let k_idx = normalize_to (Some t_idx) idx in
                KLet(t_idx, KUnit,
                  KSeq(k_idx, KLet(d, KUnit, KArrGet(d, id, t_idx))))))

  | IndexSet1 (base, idx, v) ->
      let (_, id) = resolve_arr_base "a.(i) <- v" base in
      let assign =
        match idx with
        | Int k ->
            let tv = new_temp () in
            let kv = normalize_to (Some tv) v in
            KLet(tv, KUnit, KSeq(kv, KArrSetStatic(id, k, tv)))
        | _ ->
            let t_idx = new_temp () in
            let tv = new_temp () in
            let k_idx = normalize_to (Some t_idx) idx in
            let kv = normalize_to (Some tv) v in
            KLet(t_idx, KUnit,
              KSeq(k_idx,
                KLet(tv, KUnit,
                  KSeq(kv, KArrSet(id, t_idx, tv)))))
      in
      set_result dest assign

  | App ("Array.get", [a; i]) -> normalize_to dest (Index1 (a, i))
  | App ("Array.set", [a; i; v]) -> normalize_to dest (IndexSet1 (a, i, v))

  | App ("Array.length", [a]) when static_array a <> None ->
      let (n, _) = Hashtbl.find arr_dims (Option.get (static_array a)) in
      bind_or_unit dest (KInt n)

  | App ("Array.length", [a]) ->
      let t = new_temp () in
      seq_alloc dest [normalize_to (Some t) a] (fun d -> KArrayLen (d, t))

  | App ("Array.make", [n; v]) ->
      let constant =
        match strip_loc n, strip_loc v with
        | Int n, ((Int _ | Bool _ | Float _ | Nil) as v)
          when n >= 0 && n <= max_literal_array ->
            (match normalize_to (Some "") v with
             | KLet (_, KInt k, KUnit) -> Some (n, k)
             | _ -> None)
        | _ -> None in
      (match constant with
       | Some (n, k) -> seq_alloc dest [] (fun d -> KArrayConst (d, n, k))
       | None ->
           let (temps, ks) = normalize_each [n; v] in
           seq_alloc dest ks (fun d ->
             KArrayMake (d, List.nth temps 0, List.nth temps 1)))

  | Match (scrut, arms) ->
      (* Phase D / D5: decision-tree pattern compilation (Maranget).
         The scrutinee handle is normalized into one temp, and each
         occurrence's tag/field is read at most ONCE per decision-tree
         path (never once per arm) — see [compile_match]. Typing (D3)
         already proved every match exhaustive and irredundant, so the
         tree needs no failure leaf: on a complete ctor column the
         LAST ctor's subtree becomes the untested else-branch
         (defensive fallthrough — a tag outside the tested set is
         impossible by construction, and eliding the final test saves
         two commands per match vs. a trap arm). *)
      let t_s = new_temp () in
      let k_s = normalize_to (Some t_s) scrut in
      (* An or-pattern is one row per alternative, sharing the body. *)
      let rows =
        List.concat_map (fun (p, body) ->
          List.map (fun p -> ([p], [], body)) (expand_or p)) arms in
      KLet (t_s, KUnit, KSeq (k_s, compile_match dest [t_s] rows))

  | Region (tr, body) ->
      (* Phase C / C3+C5. Normalize the body with the same [dest] so
         the body's final value still lands in [d]. For primitive
         returns the scoreboard write survives NBT truncation directly.
         For TList TInt returns the deep-copy walker in codegen_cfg
         reads [d] as the child-region root handle and overwrites it
         with the new parent-region handle before truncation fires.
         The return type is read from the [tr] ref that typing.ml
         wrote into during its infer pass on this function's body.
         [dest] is captured on the KRegion constructor so cfg_build's
         lowering can emit IRegionExit with the right destination
         even when an enclosing KSeq passes [~dest:None]. *)
      if !region_depth > 3 then
        failwith "region (fun () -> ...) blocks can be nested at most 4 deep";
      incr region_depth;
      let k = normalize_to dest body in
      decr region_depth;
      KRegion (k, !tr, dest)

  (* Phase F: a raw Lambda should never reach here — for_lift.ml fully
     converts every Lambda into a Closure before knormal ever runs
     (§13.12 F1 sub-decision 3). Kept only for match exhaustiveness /
     defensive correctness; a loud failure here means for_lift missed
     a case, which is itself a bug worth surfacing loudly. *)
  | When _ -> failwith "internal error: `when` outside a match arm"
  | LetFun _ | LetAnd _ | Annot _ | Sugar _ | Apply _ ->
      failwith "internal error: local function or surface syntax reached knormal"
  | Lambda (_, _) ->
      failwith "internal error: raw Lambda reached knormal — for_lift \
                should have converted it to Closure"

  (* Phase F (F2 completion): closure construction. Lowers uniformly to
     KClosureMake regardless of the eventual Known/Escaping
     classification — F3/F4 (closure_spec.ml) rewrite away every Known
     use post-inline; whatever's left (Escaping, or budget-exceeded)
     reaches codegen_cfg's loud F5-deferred stub. Mirrors the Cons
     arm: every captured expr is normalized into a temp regardless of
     dest (so nested side effects still evaluate), the allocation
     itself is dropped when dest is None (pure expression).

     Defensive: a captured free variable bound in [arr_env] is a
     compile-time-only static-array/matrix storage id, NOT a real
     scoreboard scalar — normalizing it here as an ordinary value would
     silently read a nonexistent vreg (garbage/0). Ordinary call
     arguments have a real fix for this (the [Var name when
     Hashtbl.mem arr_env name] arm in the generic [App] case below,
     which emits a "#arr:<aid>" pseudo-arg that Monomorphize.run
     consumes to clone a specialized callee). Closures have no
     equivalent: [IClosureMake] constructs a value once and the
     resulting closure is later invoked indirectly through F5's
     apply-dispatch runtime, which has no per-call-site knowledge of
     which array shape to specialize against — the monomorphization
     model this compiler uses is fundamentally call-site-driven and
     doesn't extend to closures's single, uniform runtime
     representation. Rather than silently emit a call to a helper that
     Monomorphize can never find a call site to clone (which is exactly
     what happened before this check existed: the helper became a
     permanent [is_template] orphan, never emitted, while the caller
     still referenced it by name), fail loudly here — same posture as
     the HOF-factory-return/ref-then-call diagnostic in the generic
     [App] arm below. *)
  | Closure (fname, captured_exprs) ->
      List.iter (fun e -> match e with
        | Var name when Hashtbl.mem arr_env name ->
            let u = Srcloc.user_var name in
            Srcloc.at_name name @@ fun () ->
            failwith (Printf.sprintf
              "a lambda in '%s' uses the array '%s' from its \
               surroundings, but lambdas cannot capture static arrays or \
               matrices; pass '%s' as an explicit argument to a named \
               helper function instead"
              (Srcloc.user_fun fname) u u)
        | _ -> ()
      ) captured_exprs;
      let (temps, ks) = normalize_each captured_exprs in
      seq_alloc dest ks (fun d -> KClosureMake (d, fname, temps))

  | Nil ->
      (* Empty list sentinel: -1, per §4.2. *)
      bind_or_unit dest (KInt (-1))

  | Cons (h, t) ->
      (* Evaluate both operands into temps regardless of dest, mirroring
         the BinOp pattern — if dest is None we still evaluate sub-
         expressions (for any nested side effects) and drop the cons
         allocation itself (pure expression; regions reclaim). *)
      let t_h = new_temp () in
      let t_t = new_temp () in
      let k_h = normalize_to (Some t_h) h in
      let k_t = normalize_to (Some t_t) t in
      (match dest with
       | None ->
           KLet(t_h, KUnit,
             KSeq(k_h,
               KLet(t_t, KUnit, k_t)))
       | Some d ->
           KLet(t_h, KUnit,
             KSeq(k_h,
               KLet(t_t, KUnit,
                 KSeq(k_t,
                   KLet(d, KUnit, KCons(d, t_h, t_t)))))))

  | App ("head", [arg]) ->
      macro_read dest arg (fun d t -> KHead (d, t))

  | App ("tail", [arg]) ->
      macro_read dest arg (fun d t -> KTail (d, t))

  (* Phase N / N11: int<->float conversions. to_float(a) = a * 65536;
     to_int(a) = a / 65536 (truncates fractional part). Both lower to
     a regular int IBinOp against a fresh $c65536 temp; codegen uses
     the existing Mult/Div helpers so no new lowering. Constraint:
     to_float(a) overflows int32 for |a| >= 32768 — caller's
     responsibility since we don't emit a runtime check. *)
  | App ("to_float", [a]) ->
      scale_binop dest Mult a
  | App ("to_int", [a]) ->
      scale_binop dest Div a

  (* Phase N §12.1 + Phase Math: identity bit-reinterpretation. Both
     directions lower to the same code as the inner expression — the
     coercion is purely in typing. No codegen changes needed. *)
  | App ("raw_of_float", [a]) | App ("float_of_raw", [a]) ->
      normalize_to dest a

  | App ("is_nil", [arg]) ->
      (* Desugar to equality against the -1 sentinel. KBinOp Eq already
         lowers to the standard boolean-as-int compile. *)
      let t_l = new_temp () in
      let k_l = normalize_to (Some t_l) arg in
      (match dest with
       | None -> KLet(t_l, KUnit, k_l)
       | Some d ->
           let t_neg = new_temp () in
           KLet(t_l, KUnit,
             KSeq(k_l,
               KLet(t_neg, KInt (-1),
                 KLet(d, KBinOp(Eq, t_l, t_neg), KUnit)))))

  | Tuple es ->
      (* D7: a tuple is a single-ctor ADT cell {tag:0, f0...} — same
         allocation as a ctor application, with the fixed tag 0 (the
         tag is never read: tuple matches dispatch on the complete
         single-ctor signature with zero tag tests). With no ambient
         dest the allocation is dropped but element sub-expressions
         still evaluate (Cons/ctor precedent). *)
      let (temps, ks) = normalize_each es in
      seq_alloc dest ks (fun d -> KAdtAlloc (d, 0, temps))

  | Record fields ->
      (* D8: same {tag:0, f0...} cell as a tuple. Fields evaluate in
         SOURCE order (the literal's order), then the allocation takes
         the temps in DECL order so f<k> always means decl field k. *)
      let decl =
        match fields with
        | (f0, _) :: _ -> record_decl_of_field f0
        | [] -> failwith "internal error: empty record literal survived typing"
      in
      let with_temps = List.map (fun (f, e) -> (f, new_temp (), e)) fields in
      let ks =
        List.map (fun (_, t, e) -> normalize_to (Some t) e) with_temps in
      let ordered =
        List.map (fun (f, _) ->
          let (_, t, _) =
            List.find (fun (f', _, _) -> f' = f) with_temps in
          t) decl
      in
      seq_alloc dest ks (fun d -> KAdtAlloc (d, 0, ordered))

  | Field (e, f) ->
      (* D8: r.x — single-field read through the obj_f<k> macro getter
         (3 cmds), mirroring the head/tail arms. With no ambient dest
         the read is skipped (KFieldGet is never DCE'd, so emitting it
         would cost 3 dead commands). *)
      let (_, idx, _) = Hashtbl.find Typing.record_fields f in
      macro_read dest e (fun d t -> KFieldGet (d, t, idx))

  | App (f, args) when Typing.is_constructor f ->
      (* Phase D / D5: constructor application. Normalize every field
         into a temp, then allocate one tagged objpool cell. With no
         ambient dest the allocation is dropped (pure expression;
         regions reclaim) but field sub-expressions still evaluate,
         mirroring the Cons arm. *)
      let (_, _, tag) = Hashtbl.find Typing.ctor_info f in
      let (temps, ks) = normalize_each args in
      seq_alloc dest ks (fun d -> KAdtAlloc (d, tag, temps))

  (* Phase F (F2 completion): calling a closure handle held in a local
     var/param. Lowers uniformly to KApply regardless of the eventual
     Known/Escaping classification — closure_spec.ml (F3/F4) rewrites
     Known-classified sites into an ordinary KCall-shaped ICall against
     a (possibly specialized) callee; whatever's left reaches
     codegen_cfg's loud F5-deferred stub. The apply always runs
     (mirrors App's own None-dest case below) since dispatching through
     a closure may have effects even when the result is unused. *)
  | App (f, args) when Hashtbl.mem closure_env f
                       || not (Hashtbl.mem Typing.fun_sigs f) ->
      let rec bind_args args acc = match args with
        | [] -> KApply (dest, f, List.rev acc)
        | h :: t ->
            let tmp = new_temp () in
            KSeq (normalize_to (Some tmp) h, bind_args t (tmp :: acc))
      in
      bind_args args []

  | App (f, args) ->
      let rec bind_args args acc = match args with
        | [] ->
            let call = KCall(f, List.rev acc) in
            (match dest with
             | Some d -> KSeq(call, KLet(d, KVar "$ret", KUnit))
             | None -> call)
        | Var name :: t when Hashtbl.mem arr_env name ->
            (* Passing an array-bound name to a function: emit a pseudo
               "#arr:<aid>" token instead of a runtime vreg. Monomorphize
               consumes these and rewrites the call to a specialized clone. *)
            let aid = Hashtbl.find arr_env name in
            let pseudo = "#arr:" ^ aid in
            bind_args t (pseudo :: acc)
        | h :: t ->
            let tmp = new_temp () in
            KSeq(normalize_to (Some tmp) h, bind_args t (tmp :: acc))
      in
      bind_args args []

(* ---- Phase D / D5: pattern-matrix compilation (Maranget) ----------

   A row is (patterns, bindings, body): [patterns] is aligned
   position-for-position with the [occs] occurrence-vreg list,
   [bindings] accumulates (binder, occ_vreg) pairs discharged when a
   PVar is consumed by specialization, and [body] is the arm's source
   expression, normalized only at the leaf.

   Invariants inherited from typing (D3, full Maranget usefulness):
   the matrix is exhaustive and irredundant. Consequences used here:
   - the matrix is never empty at a leaf ([] is a hard internal error);
   - an int column always has an irrefutable default row;
   - on a complete ctor column the default matrix may be empty (all
     rows refutable) — the last ctor's subtree is the else-branch.

   Wildcard/var rows are duplicated into every specialization (standard
   decision-tree behavior), so an arm body can be normalized more than
   once. Each normalization mints fresh temps, and duplicated paths are
   mutually exclusive at runtime, so this is a code-size cost only.

   Tag dispatch emits [t_tag == <k>] as an IConst + IBinOp Eq feeding
   KIf — scoreboard-only, one storage read per occurrence via KTagGet.
   The 1-cmd [execute if score ... matches <k>] form is the same
   future peephole B7 documented for is_nil. *)
(* ---- shared arm shapes that recurse into [normalize_to] ---- *)

(* `m.(i).(j)` of a matrix: one flat index, i * columns + j. *)
and matrix_get dest base i j =
  let (name, id) = resolve_arr_base "m.(i).(j)" base in
  let cols = matrix_cols "m.(i).(j)" name in
  (match dest with
   | None -> KUnit
   | Some d ->
       (match i, j with
        | Int ki, Int kj ->
            let flat = ki * cols + kj in
            KLet(d, KUnit, KArrGetStatic(d, id, flat))
        | _ ->
            (* Normalize i and j to temps, then compute flat = i*cols + j. *)
            let t_i = new_temp () in
            let t_j = new_temp () in
            let t_cols = new_temp () in
            let t_mul = new_temp () in
            let t_flat = new_temp () in
            let k_i = normalize_to (Some t_i) i in
            let k_j = normalize_to (Some t_j) j in
            KLet(t_i, KUnit,
              KSeq(k_i,
                KLet(t_j, KUnit,
                  KSeq(k_j,
                    KLet(t_cols, KInt cols,
                      KLet(t_mul, KBinOp(Mult, t_i, t_cols),
                        KLet(t_flat, KBinOp(Add, t_mul, t_j),
                          KLet(d, KUnit, KArrGet(d, id, t_flat)))))))))))

and matrix_set dest base i j v =
  let (name, id) = resolve_arr_base "m.(i).(j) <- v" base in
  let cols = matrix_cols "m.(i).(j) <- v" name in
  let assign =
    match i, j with
    | Int ki, Int kj ->
        let flat = ki * cols + kj in
        let tv = new_temp () in
        let kv = normalize_to (Some tv) v in
        KLet(tv, KUnit, KSeq(kv, KArrSetStatic(id, flat, tv)))
    | _ ->
        let t_i = new_temp () in
        let t_j = new_temp () in
        let t_cols = new_temp () in
        let t_mul = new_temp () in
        let t_flat = new_temp () in
        let tv = new_temp () in
        let k_i = normalize_to (Some t_i) i in
        let k_j = normalize_to (Some t_j) j in
        let kv = normalize_to (Some tv) v in
        KLet(t_i, KUnit,
          KSeq(k_i,
            KLet(t_j, KUnit,
              KSeq(k_j,
                KLet(t_cols, KInt cols,
                  KLet(t_mul, KBinOp(Mult, t_i, t_cols),
                    KLet(t_flat, KBinOp(Add, t_mul, t_j),
                      KLet(tv, KUnit,
                        KSeq(kv, KArrSet(id, t_flat, tv))))))))))
  in
  set_result dest assign

(* Normalize each expression into its own fresh temp. Mints ALL the
   temps first, then normalizes via List.map2 — exactly the order the
   Closure/Tuple/ctor-App arms used. NOT interchangeable with
   [emit_arr_lit]'s fold_right2 scheme below: the two normalize
   sub-expressions in opposite orders, and nested [new_temp] calls
   inside those sub-expressions make the order observable in $tN
   numbering. *)
and normalize_each (es : expr list) : string list * kexpr list =
  let temps = List.map (fun _ -> new_temp ()) es in
  let ks = List.map2 (fun e t -> normalize_to (Some t) e) es temps in
  (temps, ks)

(* Array-literal shape (1D and flattened matrix): constant fold to
   KArrLitConst when every element is a literal int, else normalize
   each element to a fresh temp and chain them. *)
and emit_arr_lit (id : string) (elems : expr list) : kexpr =
  match all_ints elems with
  | Some ks -> KArrLitConst(id, ks)
  | None ->
      let temps = List.map (fun _ -> new_temp ()) elems in
      let lit = KArrLitDyn(id, temps) in
      List.fold_right2
        (fun el t acc ->
           let k_el = normalize_to (Some t) el in
           KSeq(k_el, acc))
        elems temps lit

(* to_float / to_int shape: binop the operand against the Q16.16 scale
   constant 65536 (Mult to widen, Div to truncate). *)
and scale_binop (dest : string option) (op : binop) (a : expr) : kexpr =
  let t_a = new_temp () in
  let t_scale = new_temp () in
  let k_a = normalize_to (Some t_a) a in
  let op_instr = match dest with
    | Some d -> KLet(d, KBinOp(op, t_a, t_scale), KUnit)
    | None -> KUnit in
  KLet(t_a, KUnit,
    KSeq(k_a,
      KLet(t_scale, KInt 65536, op_instr)))

(* Single-operand macro-getter read shape (head/tail/Field): normalize
   the object into a temp, then read through [mk] into the dest. With
   no ambient dest the read is skipped (the getter ops are never DCE'd,
   so emitting one would cost 3 dead commands) but the operand still
   evaluates for its effects. *)
and macro_read (dest : string option) (e : expr)
    (mk : string -> string -> kexpr) : kexpr =
  let t = new_temp () in
  let k = normalize_to (Some t) e in
  match dest with
  | None -> KLet(t, KUnit, k)
  | Some d ->
      KLet(t, KUnit,
        KSeq(k,
          KLet(d, KUnit, mk d t)))

(* Join neighbours whose rows are the very same (possible only when the
   alternatives of one or-pattern lead there), so the shared body is
   lowered once. [None] = never joined. *)
and group_same_rows :
    'k. ('k * (Ast.pattern list * (string * string) list * Ast.expr) list
              option) list
    -> 'k list list = fun l ->
  let same a b =
    List.compare_lengths a b = 0
    && List.for_all2 (fun (ps, bs, e) (ps', bs', e') ->
         e == e' && ps = ps' && bs = bs') a b in
  List.fold_right (fun (k, rows) acc ->
    match rows, acc with
    | Some r, (ks, Some r') :: rest when same r r' -> (k :: ks, rows) :: rest
    | _ -> ([k], rows) :: acc) l []
  |> List.map fst

(* A call of a function in builtins.ml. Operands go left to right. *)
and string_op dest f args : kexpr =
  let before = ref [] in
  let arg e =
    match strip_loc e with
    | Int n -> Str_op.K n
    | Bool b -> Str_op.K (Bool.to_int b)
    | Str s -> Str_op.K (Str_op.literal s)
    | _ ->
        let t = new_temp () in
        before := normalize_to (Some t) e :: !before;
        Str_op.V t in
  (* What makes up a string: joins inside a join, or in what is printed,
     are part of it. *)
  let rec pieces e : Str_op.piece list =
    match e with
    | Loc (l, e) -> Srcloc.with_loc l (fun () -> pieces e)
    | Str s -> [ Text s ]
    | App ("String.cat", [ a; b ]) -> let a = pieces a in a @ pieces b
    | App ("Stdlib.string_of_int", [ a ]) -> [ Hole (Int, arg a) ]
    | App ("Stdlib.string_of_bool", [ a ]) -> [ Hole (Bool, arg a) ]
    | App (f, Str fmt :: args) when f = Builtins.string_format ->
        List.concat (formatted fmt args)
    | App (f, [ n; c ]) when Builtins.base f = "String.make"
                             && strip_loc n = Int 1 -> [ Hole (Chr, arg c) ]
    | e -> [ Hole (Str, arg e) ]
  (* a list for each stretch between two `%!` *)
  and formatted fmt args : Str_op.piece list list =
    let args = ref args in
    let parts = List.map (function
      | Builtins.Text t -> Some [ Str_op.Text t ]
      | Builtins.Flush -> None
      | Builtins.Hole h ->
          let e = List.hd !args in
          args := List.tl !args;
          Some (if h = Str then pieces e else [ Str_op.Hole (h, arg e) ]))
      (Builtins.parse_format fmt) in
    List.fold_right (fun p acc ->
      match p, acc with
      | None, _ -> [] :: acc
      | Some ps, l :: r -> (ps @ l) :: r
      | Some ps, [] -> [ ps ]) parts [ [] ] in
  let after_operands k =
    List.fold_left (fun acc k -> KSeq (k, acc)) k !before in
  let value op =
    let op = Str_op.fold op in
    after_operands (match op, dest with
      | (`Const _ | `Copy _), None -> KUnit
      | `Op op, None when Str_op.is_pure op -> KUnit
      | `Const k, Some d | `Copy (K k), Some d -> KLet (d, KInt k, KUnit)
      | `Copy (V v), Some d -> KLet (d, KVar v, KUnit)
      | `Op op, None -> KString (None, op)
      | `Op op, Some d -> KLet (d, KUnit, KString (dest, op))) in
  let effects ops =
    let ops = List.map (fun op -> KString (None, op)) ops in
    set_result dest (after_operands
      (List.fold_right (fun k acc -> if acc = KUnit then k else KSeq (k, acc))
         ops KUnit)) in
  let print ps = effects [ Str_op.Print ps ] in
  let site () = Builtins.site f in
  match Builtins.base f, args with
  | f, Str fmt :: args when f = Builtins.print_format ->
      let rec go = function
        | [] -> []
        | [ [] ] -> []
        | [ ps ] -> [ Str_op.Print ps ]
        | [] :: r -> Str_op.Flush :: go r
        | ps :: r -> Str_op.Print ps :: Str_op.Flush :: go r in
      effects (go (formatted fmt args))
  | ("String.cat" | "Printf.sprintf" | "Stdlib.string_of_int"
    | "Stdlib.string_of_bool"), _ ->
      let ps = pieces (App (f, args)) in
      value (Join ps)
  | "String.make", [ n; _ ] when strip_loc n = Int 1 ->
      let ps = pieces (App (f, args)) in
      value (Join ps)
  | "Stdlib.print_string", [ s ] -> print (pieces s)
  | "Stdlib.print_endline", [ s ] ->
      let ps = pieces s in
      print (ps @ [ Text "\n" ])
  | "Stdlib.print_int", [ n ] -> print [ Hole (Int, arg n) ]
  | "Stdlib.print_char", [ c ] -> print [ Hole (Chr, arg c) ]
  | "Stdlib.print_newline", [] -> print [ Text "\n" ]
  | "Stdlib.flush", [] -> effects [ Flush ]
  | "String.length", [ s ] -> value (Length (arg s))
  | "String.equal", [ a; b ] -> let a = arg a in value (Equal (a, arg b))
  | "String.differ", [ a; b ] -> let a = arg a in value (Differ (a, arg b))
  | "String.compare", [ a; b ] -> let a = arg a in value (Compare (a, arg b))
  | "String.get", [ s; i ] ->
      let s = arg s in value (Get (site (), s, arg i))
  | "String.sub", [ s; i; n ] ->
      let s = arg s in let i = arg i in value (Sub (site (), s, i, arg n))
  | "String.make", [ n; c ] ->
      let n = arg n in value (Make (site (), n, arg c))
  | "Char.chr", [ n ] -> value (Chr (site (), arg n))
  | "Stdlib.int_of_string_opt", [ s ] ->
      let s = arg s in
      (match dest with
       | None -> after_operands KUnit
       | Some d ->
           let tag c = let _, _, t = Hashtbl.find Typing.ctor_info c in t in
           let n = new_temp () in
           let ok = new_temp () in
           after_operands
             (KLet (n, KUnit, KSeq (KString (Some n, To_int s),
                KLet (ok, KUnit, KSeq (KString (Some ok, Parsed),
                  KIf (ok,
                       KLet (d, KUnit, KAdtAlloc (d, tag "Some", [ n ])),
                       KLet (d, KUnit, KAdtAlloc (d, tag "None", [])))))))))
  | f, _ -> failwith ("internal error: no lowering for " ^ f)

(* [body t] with [t] true when [occ] equals one of the literals [ks]. *)
and test_any (occ : string) (ks : Ast.pattern list) (body : string -> kexpr)
    : kexpr =
  let eq k cont =
    match k with
    | Ast.PStr s ->
        let t_b = new_temp () in
        KLet (t_b, KUnit,
          KSeq (KString (Some t_b, Equal (V occ, K (Str_op.literal s))),
                cont t_b))
    | k ->
    let k = match k with Ast.PInt k -> k | _ -> assert false in
    let t_c = new_temp () in
    let t_b = new_temp () in
    KLet (t_c, KInt k, KLet (t_b, KBinOp (Ast.Eq, occ, t_c), cont t_b)) in
  let rec more t = function
    | [] -> body t
    | k :: ks ->
        eq k (fun t' ->
          let t_o = new_temp () in
          KLet (t_o, KBinOp (Ast.Or, t, t'), more t_o ks)) in
  eq (List.hd ks) (fun t -> more t (List.tl ks))

and compile_match (dest : string option) (occs : string list)
    (rows : (Ast.pattern list * (string * string) list * Ast.expr) list)
    : kexpr =
  let is_irrefutable = function
    | Ast.PWild | Ast.PVar _ -> true
    (* PTuple is "refutable" for column-selection purposes even though
       the tuple ctor always matches — selecting the column unfolds the
       components (and discharges their binders) without emitting any
       test. *)
    | Ast.PInt _ | Ast.PStr _ | Ast.PCtor _ | Ast.PNil | Ast.PCons _
    | Ast.PTuple _ | Ast.PRecord _ -> false
    | Ast.PChar _ | Ast.POr _ | Ast.PAs _ | Ast.PAnnot _ -> assert false
  in
  (* `p as x` binds x to the column's occurrence and leaves p. *)
  let rows =
    if List.exists (fun (ps, _, _) ->
         List.exists (function Ast.PAs _ -> true | _ -> false) ps) rows
    then
      List.map (fun (ps, binds, body) ->
        let binds = ref binds in
        let rec strip o = function
          | Ast.PAs (p, x) -> binds := (x, o) :: !binds; strip o p
          | p -> p in
        let ps = List.map2 strip occs ps in
        (ps, !binds, body)) rows
    else rows
  in
  match rows with
  | [] ->
      failwith
        "internal error: match lowering: empty pattern matrix — typing \
         exhaustiveness invariant broken"
  | (ps, binds, body) :: below when List.for_all is_irrefutable ps ->
      (* First row matches unconditionally: discharge its binders
         against the occurrence vregs and emit the arm body. *)
      let binds =
        List.fold_left2
          (fun acc p o ->
             match p with Ast.PVar x -> (x, o) :: acc | _ -> acc)
          binds ps occs
      in
      let k_body =
        match body with
        | When (guard, e) ->
            (* A failed guard goes on with the arms below, which still
               cover every value: typing counts no guarded arm. Not with
               this arm's other alternatives: like OCaml, the first one
               that matches decides. *)
            let below = List.filter (fun (_, _, b) -> b != body) below in
            let t_g = new_temp () in
            let k_g = normalize_to (Some t_g) guard in
            let k_then = normalize_to dest e in
            KLet (t_g, KUnit,
              KSeq (k_g, KIf (t_g, k_then, compile_match dest occs below)))
        | body -> normalize_to dest body
      in
      List.fold_left
        (fun acc (x, o) -> KSeq (KLet (x, KVar o, KUnit), acc))
        k_body binds
  | (first_ps, _, _) :: _ ->
      (* Pick the leftmost column where the first row is refutable —
         guarantees progress (the first row is not all-irrefutable). *)
      let col =
        let rec find i = function
          | [] ->
              failwith
                "internal error: match lowering: no refutable column"
          | p :: rest -> if is_irrefutable p then find (i + 1) rest else i
        in
        find 0 first_ps
      in
      let occ = List.nth occs col in
      let occs_rest = List.filteri (fun i _ -> i <> col) occs in
      let split_row (ps, binds, body) =
        (List.nth ps col, List.filteri (fun i _ -> i <> col) ps, binds, body)
      in
      (* Default matrix: rows whose column pattern is irrefutable. *)
      let default_rows =
        List.filter_map
          (fun row ->
             let (p, rest, binds, body) = split_row row in
             match p with
             | Ast.PWild -> Some (rest, binds, body)
             | Ast.PVar x -> Some (rest, (x, occ) :: binds, body)
             | _ -> None)
          rows
      in
      let first_refutable =
        let (p, _, _, _) =
          split_row
            (List.find (fun r -> let (p, _, _, _) = split_row r in
                                  not (is_irrefutable p)) rows)
        in p
      in
      (match first_refutable with
       | Ast.PInt _ | Ast.PStr _ ->
           (* Int or string column: compare the occurrence against each
              literal. These never complete their signature, so
              exhaustiveness guarantees a default row exists. *)
           let lits =
             List.fold_left
               (fun acc row ->
                  let (p, _, _, _) = split_row row in
                  match p with
                  | (Ast.PInt _ | Ast.PStr _) when not (List.mem p acc) ->
                      acc @ [p]
                  | _ -> acc)
               [] rows
           in
           let specialize_literal k =
             List.filter_map
               (fun row ->
                  let (p, rest, binds, body) = split_row row in
                  match p with
                  | Ast.PInt _ | Ast.PStr _ when p = k ->
                      Some (rest, binds, body)
                  | Ast.PWild -> Some (rest, binds, body)
                  | Ast.PVar x -> Some (rest, (x, occ) :: binds, body)
                  | _ -> None)
               rows
           in
           if default_rows = [] then
             failwith
               "internal error: match lowering: int column without a \
                default row — \
                typing exhaustiveness invariant broken";
           let else_k = compile_match dest occs_rest default_rows in
           List.fold_right
             (fun group acc ->
                test_any occ group (fun t_b ->
                  KIf (t_b,
                       compile_match dest occs_rest
                         (specialize_literal (List.hd group)),
                       acc)))
             (group_same_rows
                (List.map (fun k -> (k, Some (specialize_literal k))) lits))
             else_k
       | Ast.PCtor (c0, _) ->
           (* ADT column: read the tag ONCE, then an Eq-chain over the
              ctors present. Complete signature → last ctor's subtree
              is the untested else-branch (defensive fallthrough). *)
           let heads =
             List.fold_left
               (fun acc row ->
                  let (p, _, _, _) = split_row row in
                  match p with
                  | Ast.PCtor (c, _) when not (List.mem c acc) -> acc @ [c]
                  | _ -> acc)
               [] rows
           in
           let (owner, _, _) = Hashtbl.find Typing.ctor_info c0 in
           let (_, all_ctors) = Hashtbl.find Typing.adt_decls owner in
           let complete =
             List.for_all (fun (cn, _) -> List.mem cn heads) all_ctors
           in
           let branch_for c =
             let (_, fields, _) = Hashtbl.find Typing.ctor_info c in
             let ar = List.length fields in
             compile_unfold_column dest occ occs_rest split_row rows ar
               (function
                 | Ast.PCtor (c', subs) when c' = c -> Some subs
                 | _ -> None)
           in
           (* Constructors an or-pattern sends to the same rows without
              looking inside (`A | B -> e`) share one test and one branch. *)
           let blind_rows c =
             let mine =
               List.filter_map (fun row ->
                 let (p, rest, binds, body) = split_row row in
                 match p with
                 | Ast.PCtor (c', subs) when c' = c ->
                     Some (List.for_all (( = ) Ast.PWild) subs,
                           (Ast.PWild :: rest, binds, body))
                 | Ast.PCtor _ -> None
                 | p -> Some (true, (p :: rest, binds, body))) rows in
             if List.for_all fst mine then Some (List.map snd mine) else None
           in
           let heads =
             group_same_rows (List.map (fun c -> (c, blind_rows c)) heads) in
           let branch_for group = branch_for (List.hd group) in
           let tests, else_k =
             if complete then
               match List.rev heads with
               | last :: rev_init -> (List.rev rev_init, branch_for last)
               | [] -> assert false
             else begin
               if default_rows = [] then
                 failwith
                   "internal error: match lowering: incomplete ctor \
                    column without a \
                    default row — typing exhaustiveness invariant broken";
               (heads, compile_match dest occs_rest default_rows)
             end
           in
           if tests = [] then
             (* Single-ctor complete signature: no tag read needed. *)
             else_k
           else begin
             let t_tag = new_temp () in
             let chain =
               List.fold_right
                 (fun group acc ->
                    let tag c =
                      let (_, _, tag) = Hashtbl.find Typing.ctor_info c in tag in
                    test_any t_tag
                      (List.map (fun c -> Ast.PInt (tag c)) group) (fun t_b ->
                      KIf (t_b, branch_for group, acc)))
                 tests else_k
             in
             KLet (t_tag, KUnit, KSeq (KTagGet (t_tag, occ), chain))
           end
       | Ast.PTuple ps0 ->
           (* D7: tuple column — an always-complete single-ctor
              signature, so NO test is emitted (the D5 single-ctor rule
              with zero tag reads). Components unfold in place; the
              used-fields filter keeps `_` components from emitting an
              obj_f<k> read. *)
           let ar = List.length ps0 in
           compile_unfold_column dest occ occs_rest split_row rows ar
             (function
               | Ast.PTuple subs -> Some subs
               | _ -> None)
       | Ast.PRecord fields0 ->
           (* D8: record column. Rows normalize to decl-order sub-
              pattern vectors (missing fields = PWild), after which
              this is exactly the tuple case: always-complete single-
              ctor signature, no test, used-fields filter (an omitted
              or `_` field emits NO obj_f<k> read). *)
           let decl =
             match fields0 with
             | (f0, _) :: _ -> record_decl_of_field f0
             | [] ->
                 failwith
                   "internal error: match lowering: empty record \
                    pattern survived typing"
           in
           let ar = List.length decl in
           let to_vec fields =
             List.map (fun (f, _) ->
               match List.assoc_opt f fields with
               | Some p -> p
               | None -> Ast.PWild) decl
           in
           compile_unfold_column dest occ occs_rest split_row rows ar
             (function
               | Ast.PRecord fields -> Some (to_vec fields)
               | _ -> None)
       | Ast.PNil | Ast.PCons _ ->
           (* D6: TList column. The two-ctor signature {[], ::} is
              discriminated by a single Eq-against--1 compare on the
              HANDLE — no tag read, ever (§13.5 D6 note): a non-nil
              TList handle always points at a tag-1 cell. Same 2-cmd
              IConst+Eq sequence is_nil desugars to.
              Shape: [if occ == -1 then <nil rows> else <cons rows>].
              The nil specialization keeps default rows, so when no
              PNil head appears it degenerates to the default matrix;
              exhaustiveness guarantees it is then non-empty. *)
           let has_cons =
             List.exists
               (fun row ->
                  let (p, _, _, _) = split_row row in
                  match p with Ast.PCons _ -> true | _ -> false)
               rows
           in
           let nil_rows =
             List.filter_map
               (fun row ->
                  let (p, rest, binds, body) = split_row row in
                  match p with
                  | Ast.PNil -> Some (rest, binds, body)
                  | Ast.PWild -> Some (rest, binds, body)
                  | Ast.PVar x -> Some (rest, (x, occ) :: binds, body)
                  | _ -> None)
               rows
           in
           if nil_rows = [] then
             failwith
               "internal error: match lowering: list column without \
                a [] or default \
                row — typing exhaustiveness invariant broken";
           let then_k = compile_match dest occs_rest nil_rows in
           let else_k =
             if has_cons then begin
               (* Cons branch: sub-occurrences read through the
                  existing KHead/KTail (they ARE the field getters,
                  3 cmds each), and only when some sub-pattern
                  inspects or binds — same used-fields filter as
                  KFieldGet (both are never DCE'd). *)
               let t_h = new_temp () in
               let t_t = new_temp () in
               let spec_rows =
                 List.filter_map
                   (fun row ->
                      let (p, rest, binds, body) = split_row row in
                      match p with
                      | Ast.PCons (ph, pt) ->
                          Some (ph :: pt :: rest, binds, body)
                      | Ast.PWild ->
                          Some (Ast.PWild :: Ast.PWild :: rest,
                                binds, body)
                      | Ast.PVar x ->
                          Some (Ast.PWild :: Ast.PWild :: rest,
                                (x, occ) :: binds, body)
                      | _ -> None)
                   rows
               in
               let used_h =
                 List.exists
                   (fun (ps, _, _) -> List.nth ps 0 <> Ast.PWild)
                   spec_rows
               and used_t =
                 List.exists
                   (fun (ps, _, _) -> List.nth ps 1 <> Ast.PWild)
                   spec_rows
               in
               let sub =
                 compile_match dest (t_h :: t_t :: occs_rest) spec_rows
               in
               let sub =
                 if used_t then KSeq (KTail (t_t, occ), sub) else sub
               in
               if used_h then KSeq (KHead (t_h, occ), sub) else sub
             end
             else begin
               if default_rows = [] then
                 failwith
                   "internal error: match lowering: list column \
                    without a :: or \
                    default row — typing exhaustiveness invariant \
                    broken";
               compile_match dest occs_rest default_rows
             end
           in
           let t_c = new_temp () in
           let t_b = new_temp () in
           KLet (t_c, KInt (-1),
             KLet (t_b, KBinOp (Ast.Eq, occ, t_c),
               KIf (t_b, then_k, else_k)))
       | Ast.PWild | Ast.PVar _ | Ast.PChar _ | Ast.POr _ | Ast.PAs _
       | Ast.PAnnot _ -> assert false)

(* Shared tail of the three component-unfolding columns (PCtor fields,
   PTuple, PRecord — always-complete signatures whose components unfold
   in place). Mints one temp per component, specializes the rows —
   [expand] maps a matching refutable head pattern to its [ar]
   sub-patterns; wildcard/var rows pad with PWild (var rows also bind
   the occurrence); any other head drops the row — then recurses.
   Reads only the fields some sub-pattern inspects or binds
   — KFieldGet is never DCE'd (hidden $arr_result write),
   so an unused read would cost 3 dead commands. *)
and compile_unfold_column (dest : string option) (occ : string)
    (occs_rest : string list)
    (split_row :
       Ast.pattern list * (string * string) list * Ast.expr ->
       Ast.pattern * Ast.pattern list * (string * string) list * Ast.expr)
    (rows : (Ast.pattern list * (string * string) list * Ast.expr) list)
    (ar : int)
    (expand : Ast.pattern -> Ast.pattern list option) : kexpr =
  let f_temps = List.init ar (fun _ -> new_temp ()) in
  let spec_rows =
    List.filter_map
      (fun row ->
         let (p, rest, binds, body) = split_row row in
         match p with
         | Ast.PWild ->
             Some (List.init ar (fun _ -> Ast.PWild) @ rest,
                   binds, body)
         | Ast.PVar x ->
             Some (List.init ar (fun _ -> Ast.PWild) @ rest,
                   (x, occ) :: binds, body)
         | p ->
             (match expand p with
              | Some subs -> Some (subs @ rest, binds, body)
              | None -> None))
      rows
  in
  let used = Array.make (max ar 1) false in
  List.iter
    (fun (ps, _, _) ->
       List.iteri
         (fun i p ->
            if i < ar && p <> Ast.PWild then used.(i) <- true)
         ps)
    spec_rows;
  let sub = compile_match dest (f_temps @ occs_rest) spec_rows in
  let rec add_reads i acc =
    if i < 0 then acc
    else
      add_reads (i - 1)
        (if used.(i)
         then KSeq (KFieldGet (List.nth f_temps i, occ, i), acc)
         else acc)
  in
  add_reads (ar - 1) sub

let normalize e =
  last_mark := None;
  region_depth := 0;
  Hashtbl.clear arr_env;
  Hashtbl.clear arr_dims;
  Hashtbl.clear closure_env;
  (* Phase G: seed globals after clearing so per-function locals still
     have a fresh slate but global val names resolve. *)
  reseed_globals ();
  (* ref_env is NOT cleared — ref slot bindings persist across definitions
     so that for-loop helpers can see refs defined in their enclosing
     function. Alpha-renaming keeps binder names globally unique. *)
  normalize_to (Some "$ret") e

(* Variant used when lowering a function body whose parameters may include
   array or ref types. Seeds arr_env/arr_dims/ref_env with sentinel storage
   IDs for array params (replaced at monomorphization time) and stable
   ref slot names for ref params. *)
let normalize_fun (params : (string * Ast.typ) list) (body : expr) : kexpr =
  last_mark := None;
  region_depth := 0;
  Hashtbl.clear arr_env;
  Hashtbl.clear arr_dims;
  Hashtbl.clear closure_env;
  (* Phase G: seed globals so `let f () = global_lut.(i)` resolves. *)
  reseed_globals ();
  List.iteri (fun i (name, ty) ->
    match ty with
    | TArrStatic (_, n) ->
        let sentinel = Printf.sprintf "#param%d" i in
        Hashtbl.replace arr_env name sentinel;
        Hashtbl.replace arr_dims name (n, None)
    | TMat (_, rows, cols) ->
        let sentinel = Printf.sprintf "#param%d" i in
        Hashtbl.replace arr_env name sentinel;
        Hashtbl.replace arr_dims name (rows, Some cols)
    | TFun _ -> Hashtbl.replace closure_env name ()
    | _ -> ()
  ) params;
  normalize_to (Some "$ret") body
(* Forget every table and counter above (language server re-analysis in
   one process; the compiler itself runs once per process). *)
let reset () : unit =
  Str_op.reset ();
  counter := 0;
  arr_counter := 0;
  Hashtbl.reset closure_env;
  Hashtbl.reset closure_ref_env;
  Hashtbl.reset arr_env;
  Hashtbl.reset arr_dims;
  Hashtbl.reset global_arr_env;
  Hashtbl.reset global_arr_dims;
  Hashtbl.reset ref_env;
  last_mark := None;
  region_depth := 0
