(* for_lift.ml — hoist every For loop into a fresh top-level tail-recursive
   helper function. Runs AFTER alpha and BEFORE typing/knormal.

   Desugaring: `for i = lo to hi do body done` becomes a call to a synthetic
   helper

     fun <enclosing>__forN(i, hi_p, ...fvs): unit =
       if i < hi_p then (body; <enclosing>__forN(i+1, hi_p, ...fvs))
       else ()

   where fvs are the free variables of body excluding [i] (and excluding
   refs — refs resolve to globally-stable scoreboard slot names so the
   helper body references them by name without needing to pass them).

   The helper's body is the original for body verbatim; since alpha already
   ran, all bindings are globally unique and no collisions arise. Helpers
   are appended to the program so they appear AFTER their caller in the
   driver's iteration order (so knormal's persistent ref_env is populated
   by the caller before the helper is processed). *)

open Ast

module S = Set.Make (String)
module M = Map.Make (String)

let counter = ref 0
let fresh_name parent =
  incr counter;
  let n = Printf.sprintf "%s__for%d" parent !counter in
  Hashtbl.replace Typing_core.lambda_parent n parent;
  Srcloc.register_derived ~derived:n ~from:parent Srcloc.Lifted;
  n

let fresh_hi_name () =
  incr counter;
  Printf.sprintf "__hi_%d" !counter

(* Phase F: name for a lambda-lifted helper. Deliberately does NOT
   contain the substring "__for" (unlike fresh_name) so
   [is_synthetic_name]'s substring check does not mistake it for a
   for-loop helper and skip its real typing — a lambda helper takes
   every non-ref capture as an explicit leading param, so it needs and
   gets ordinary top-level typing, unlike a for-helper. Ref-typed
   captures are borrowed by name like a for-helper's (see
   [ref_captures] below), which is why typing needs the side table. *)
let fresh_lambda_name parent =
  incr counter;
  let n = Printf.sprintf "%s__lam%d" parent !counter in
  Hashtbl.replace Typing_core.lambda_parent n parent;
  Srcloc.register_derived ~derived:n ~from:parent Srcloc.Lifted;
  n

(* Ref-typed free variables captured by each __lam helper, keyed by
   helper name. Refs are filtered out of a helper's params by
   [capture_list] (they resolve to globally-stable scoreboard slot
   names, referenced directly by name — the same mechanism for-helpers
   use), but unlike a for-helper a lambda helper IS typed as an
   ordinary top-level fun, so typing would report the borrowed name as
   an undefined variable. main.ml threads this table into
   [Typing.type_fun_def]'s [extra_env] so the borrowed refs type-check.
   (Typing cannot read it directly: for_lift already depends on Typing
   for the Let-threading oracle, so the dependency must point this
   way.) *)
let ref_captures : (string, (string * Ast.typ) list) Hashtbl.t =
  Hashtbl.create 16

(* A type from the oracle may be a guess, so a helper is given a fresh
   variable instead, which typing proper solves where the captured value
   is known. Types a variable cannot stand for are kept. *)
let unguessed (t : typ) : typ =
  match Typing_unify.tvar_bindable (Typing_unify.resolve t) with
  | None -> TVar (ref None)
  | Some _ -> t

(* The refs among [fvs], with types tied to the refs' own
   (Typing_core.borrowed_refs). *)
let ref_fvs (env : typ M.t) (fvs : S.t) : (string * typ) list =
  let refs =
    S.elements fvs
    |> List.filter_map (fun n ->
         match M.find_opt n env with
         | Some (TRef t) -> Some (n, TRef (unguessed t))
         | _ -> None) in
  List.iter (fun (n, t) -> Hashtbl.add Typing_core.borrowed_refs n t) refs;
  refs

let ref_captures_of (name : string) : (string * Ast.typ) list =
  match Hashtbl.find_opt ref_captures name with
  | Some l -> l
  | None -> []

(* ---- local functions ----------------------------------------------------

   `let rec g (ps) = b in e` becomes a top-level helper
   `<def>__rec<N>(captures, ps) = b`. Every call g(args) becomes the
   direct call helper(captures, args), so a local loop is an ordinary
   self tail call; g used as a value becomes the closure
   Closure(helper, captures), like a lambda. [lifted] maps the
   (alpha-unique) local name to its helper. *)
type lifted = {
  helper : string;
  arity : int;
  caps : (string * typ) list;
}

let lifted : (string, lifted) Hashtbl.t = Hashtbl.create 16

(* Numbers each `let rec .. and ..`. *)
let groups = ref 0

(* Helpers that capture nothing: placed before the def they come from, so
   they are typed first and are as polymorphic as a top-level function. *)
let before : def list ref = ref []

let fresh_local_name parent source =
  incr counter;
  let n = Printf.sprintf "%s__rec%d" parent !counter in
  Hashtbl.replace Typing_core.shown_as n source;
  Srcloc.register_derived ~derived:n ~from:parent Srcloc.Lifted;
  n

(* Replace uses of the local functions in [lifted] by their helpers. *)
let rec use_helpers (e : expr) : expr =
  let r = use_helpers in
  match e with
  | App (f, args) ->
      let args = List.map r args in
      (match Hashtbl.find_opt lifted f with
       | None -> App (f, args)
       | Some l ->
           if List.length args <> l.arity then
             Srcloc.at_name f (fun () ->
               raise (Typing.Error (Printf.sprintf
                 "App %s: expected %d argument(s), got %d"
                 (Srcloc.user_var f) l.arity (List.length args))));
           App (l.helper, List.map (fun (n, _) -> Var n) l.caps @ args))
  | Var f ->
      (match Hashtbl.find_opt lifted f with
       | None -> e
       | Some l -> Closure (l.helper, List.map (fun (n, _) -> Var n) l.caps))
  | Loc (l, e) -> Srcloc.with_loc l (fun () -> Loc (l, r e))
  | Int _ | Float _ | Bool _ | Str _ | Selector _ | Coord _
  | Command _ | Unit | Nil -> e
  | BinOp (op, a, b) -> let a = r a in BinOp (op, a, r b)
  | Let (x, a, b) -> let a = r a in Let (x, a, r b)
  | If (c, a, b) -> let c = r c in let a = r a in If (c, a, r b)
  | Seq (a, b) -> let a = r a in Seq (a, r b)
  | When (a, b) -> let a = r a in When (a, r b)
  | Array es -> Array (List.map r es)
  | Tuple es -> Tuple (List.map r es)
  | Closure (f, es) -> Closure (f, List.map r es)
  | Index1 (a, i) -> Index1 (r a, r i)
  | Index2 (a, i, j) -> Index2 (r a, r i, r j)
  | IndexSet1 (a, i, v) -> IndexSet1 (r a, r i, r v)
  | IndexSet2 (a, i, j, v) -> IndexSet2 (r a, r i, r j, r v)
  | Ref a -> Ref (r a)
  | Deref a -> Deref (r a)
  | RefSet (a, b) -> RefSet (r a, r b)
  | For (i, lo, hi, b) -> For (i, r lo, r hi, r b)
  | Cons (a, b) -> Cons (r a, r b)
  | Region (tr, a) -> Region (tr, r a)
  | Match (s, arms) -> Match (r s, List.map (fun (p, b) -> (p, r b)) arms)
  | Record fs -> Record (List.map (fun (f, v) -> (f, r v)) fs)
  | Field (a, f) -> Field (r a, f)
  | Lambda (ps, b) -> Lambda (ps, r b)
  | Annot (a, t) -> Annot (r a, t)
  | LetFun (rc, fs, b) ->
      LetFun (rc, List.map (fun (n, ps, t, b) -> (n, ps, t, r b)) fs, r b)
  | Sugar _ | Apply _ | LetAnd _ -> e

(* Until build_sigs runs, [fun_sigs] describes a helper to the typing
   oracle with stand-ins for whatever its annotations leave open (the
   real variables must not be bound by a guess). An oracle answer that
   mentions one gets a fresh variable per use instead ([own_tvars]). *)
let stand_ins : typ option ref list ref = ref []

let stand_in (t : typ) : typ =
  let rec ground t =
    match Typing_unify.resolve t with
    | TVar _ -> false
    | TList t | TArrDyn t | TRef t | TArrStatic (t, _) | TMat (t, _, _) ->
        ground t
    | TTuple ts | TAdt (_, ts) -> List.for_all ground ts
    | TFun (ps, r) -> List.for_all ground (r :: ps)
    | TInt | TFloat | TBool | TUnit | TSelector | TPos | TParam _ -> true in
  if ground t then t
  else begin
    let r = ref None in
    stand_ins := r :: !stand_ins;
    TVar r
  end

(* Is this def name a synthesized for helper? Used by main.ml to skip
   typing (helpers reference the enclosing function's locals directly,
   which are not in their own param env). *)
let is_synthetic_name (name : string) : bool =
  let needle = "__for" in
  let nlen = String.length needle in
  let slen = String.length name in
  let rec loop i =
    if i + nlen > slen then false
    else if String.sub name i nlen = needle then true
    else loop (i + 1)
  in
  loop 0

(* Simple free-variable collector. Ignores [bound] names. *)
let rec free_vars (bound : S.t) (e : expr) : S.t =
  match e with
  | Int _ | Float _ | Bool _ | Str _ | Selector _ | Coord _
  | Command _ | Unit -> S.empty
  | Var x -> if S.mem x bound then S.empty else S.singleton x
  | BinOp (_, e1, e2) ->
      S.union (free_vars bound e1) (free_vars bound e2)
  | Let (x, e1, e2) ->
      S.union (free_vars bound e1) (free_vars (S.add x bound) e2)
  | If (c, a, b) ->
      S.union (free_vars bound c)
        (S.union (free_vars bound a) (free_vars bound b))
  | App (f, args) ->
      (* The callee is a bare identifier, exactly like a Var read: if
         it names a local closure-typed binding (a captured HOF
         parameter or a let-bound lambda), it must be captured just
         like any other free variable, or a lambda that only ever
         CALLS a captured closure (never reads it as a plain value)
         silently loses the capture — the [Lambda] case below relies
         on this to build [fv_list] via [M.find_opt n env], and a
         global top-level function name is simply absent from [env]
         so this is a no-op for the overwhelmingly common case of
         calling an ordinary top-level function. *)
      List.fold_left (fun acc a -> S.union acc (free_vars bound a))
        (if S.mem f bound then S.empty else S.singleton f) args
  | Seq (e1, e2) -> S.union (free_vars bound e1) (free_vars bound e2)
  | Array es ->
      List.fold_left (fun acc a -> S.union acc (free_vars bound a))
        S.empty es
  | Index1 (a, i) -> S.union (free_vars bound a) (free_vars bound i)
  | Index2 (a, i, j) ->
      S.union (free_vars bound a)
        (S.union (free_vars bound i) (free_vars bound j))
  | IndexSet1 (a, i, v) ->
      S.union (free_vars bound a)
        (S.union (free_vars bound i) (free_vars bound v))
  | IndexSet2 (a, i, j, v) ->
      S.union (free_vars bound a)
        (S.union (free_vars bound i)
           (S.union (free_vars bound j) (free_vars bound v)))
  | Ref e -> free_vars bound e
  | Deref e -> free_vars bound e
  | RefSet (r, v) -> S.union (free_vars bound r) (free_vars bound v)
  | For (i, lo, hi, body) ->
      S.union (free_vars bound lo)
        (S.union (free_vars bound hi)
           (free_vars (S.add i bound) body))
  | Nil -> S.empty
  | Cons (h, t) -> S.union (free_vars bound h) (free_vars bound t)
  | Tuple es ->
      List.fold_left (fun acc a -> S.union acc (free_vars bound a))
        S.empty es
  | Record fields ->
      List.fold_left (fun acc (_, a) -> S.union acc (free_vars bound a))
        S.empty fields
  | Field (e, _) -> free_vars bound e
  | Region (_, e) -> free_vars bound e
  (* Phase F: a raw Lambda should never reach here (walk always
     converts it to Closure before computing free vars of the
     surrounding body — see the walk arm below), but stays defensively
     correct: excludes the lambda's own params, same as the real
     conversion does. *)
  | Lambda (params, body) ->
      free_vars (S.union bound (S.of_list (List.map fst params))) body
  | Closure (_, caps) ->
      List.fold_left (fun acc c -> S.union acc (free_vars bound c))
        S.empty caps
  | When (g, b) -> S.union (free_vars bound g) (free_vars bound b)
  | LetFun (_, fs, b) ->
      let bound =
        List.fold_left (fun m (n, _, _, _) -> S.add n m) bound fs in
      List.fold_left (fun acc (_, ps, _, b) ->
        S.union acc (free_vars (S.union bound (S.of_list (List.map fst ps))) b))
        (free_vars bound b) fs
  | Annot (e, _) -> free_vars bound e
  | Sugar _ | Apply _ | LetAnd _ -> S.empty
  | Loc (_, e) -> free_vars bound e
  | Match (e, arms) ->
      List.fold_left (fun acc (p, body) ->
        S.union acc (free_vars (S.union (pattern_vars p) bound) body))
        (free_vars bound e) arms

(* Phase D: names bound by a pattern (PVar binders, recursively). *)
and pattern_vars (p : pattern) : S.t = S.of_list (pattern_binders p)

(* Compute the capture list for a hoisted helper: the free vars that
   are known in [env] (S.elements order — deterministic), minus
   ref-typed ones. Refs lower to globally-stable scoreboard slot
   names; the helper body references them directly by name and does
   NOT need them as captures/params. Shared by the For and Lambda
   hoists below. *)
let capture_list (env : typ M.t) (fvs : S.t) : (string * typ) list =
  S.elements fvs
  |> List.filter_map (fun n ->
       match M.find_opt n env with
       | Some (TRef _) | None -> None
       | Some t -> Some (n, unguessed t))

(* [t], with a fresh variable for every one that stands for part of a
   local function's type: each use of the function may solve it
   differently, and typing proper links the fresh one to the truth. *)
let own_tvars (t : typ) : typ =
  let seen = ref [] in
  let rec go t =
    match Typing_unify.resolve t with
    | TVar r when List.memq r !stand_ins ->
        (match List.assq_opt r !seen with
         | Some f -> f
         | None ->
             let f = TVar (ref None) in
             seen := (r, f) :: !seen; f)
    | TList t -> TList (go t)
    | TArrDyn t -> TArrDyn (go t)
    | TRef t -> TRef (go t)
    | TArrStatic (t, n) -> TArrStatic (go t, n)
    | TMat (t, m, n) -> TMat (go t, m, n)
    | TTuple ts -> TTuple (List.map go ts)
    | TAdt (n, ts) -> TAdt (n, List.map go ts)
    | TFun (ps, r) -> TFun (List.map go ps, go r)
    | (TInt | TFloat | TBool | TUnit | TSelector | TPos | TParam _ | TVar _)
      as t -> t in
  if !stand_ins = [] then t else go t

(* [t] with a fresh variable for each unresolved one: the oracle must not
   bind the real ones by a guess, but a helper that captures such a
   binder gets its type solved by typing proper. *)
let open_tvars (t : typ) : typ =
  let saved = !stand_ins in
  stand_ins := Typing_unify.free_tvars [] t;
  let t = own_tvars t in
  stand_ins := saved;
  t

(* Walk an expression carrying a type env. Returns (new_expr, extra_defs).

   The purely-structural arms (no binder, no name minting) all route
   through [walk1]/[walk2]/[walk3] below, which sequence the child
   walks with explicit [let]s — left-to-right child order is what keeps
   fresh-name minting (a nested For/Lambda in a left child must number
   before one in a right child) and def-list concatenation stable. *)
let rec walk (parent : string) (env : typ M.t) (e : expr)
  : expr * def list =
  match e with
  | For (i, lo, hi, body) ->
      let (lo', d1) = walk parent env lo in
      let (hi', d2) = walk parent env hi in
      let body_env = M.add i TInt env in
      let (body', d3) = walk parent body_env body in
      (* Free variables in body' (minus i). Only keep ones known in env;
         ref-typed fvs are filtered (see [capture_list]). *)
      let fvs = S.remove i (free_vars (S.singleton i) body') in
      let fv_list = capture_list env fvs in
      let synth = fresh_name parent in
      Hashtbl.replace Typing_core.loop_bodies synth (i, body', ref_fvs env fvs);
      let hi_p = fresh_hi_name () in
      let params =
        (i, TInt) :: (hi_p, TInt)
        :: List.map (fun (n, t) -> (n, t)) fv_list
      in
      let fv_args = List.map (fun (n, _) -> Var n) fv_list in
      let recur =
        App (synth, BinOp (Add, Var i, Int 1) :: Var hi_p :: fv_args)
      in
      (* Both If branches must type. App currently types as TInt, Int 0
         types as TInt, so they match. The helper's declared return type
         is TUnit but typing does not check that. *)
      let helper_body =
        If (BinOp (Lt, Var i, Var hi_p),
            Seq (body', recur),
            Int 0)
      in
      let helper = Fun (synth, params, TUnit, helper_body) in
      let call = App (synth, lo' :: hi' :: fv_args) in
      (call, d1 @ d2 @ d3 @ [helper])
  | Let (x, e1, e2) ->
      let (e1', d1) = walk parent env e1 in
      (* Infer the type of e1 in the current env for threading. Typing
         errors are surfaced when main.ml later runs typing on the result. *)
      let tx =
        try Typing.infer_speculative (M.bindings env) e1
        with Typing.Error _ -> TInt
      in
      let tx = own_tvars tx in
      let env' = M.add x tx env in
      let (e2', d2) = walk parent env' e2 in
      (Let (x, e1', e2'), d1 @ d2)
  | BinOp (op, a, b) ->
      walk2 parent env (fun a b -> BinOp (op, a, b)) a b
  | If (c, a, b) ->
      walk3 parent env (fun c a b -> If (c, a, b)) c a b
  | Seq (a, b) ->
      walk2 parent env (fun a b -> Seq (a, b)) a b
  | App (f, args) ->
      let (args', defs) = walk_list parent env args in
      (App (f, args'), defs)
  | Array es ->
      let (es', defs) = walk_list parent env es in
      (Array es', defs)
  | Index1 (a, i) ->
      walk2 parent env (fun a i -> Index1 (a, i)) a i
  | Index2 (a, i, j) ->
      walk3 parent env (fun a i j -> Index2 (a, i, j)) a i j
  | IndexSet1 (a, i, v) ->
      walk3 parent env (fun a i v -> IndexSet1 (a, i, v)) a i v
  | IndexSet2 (a, i, j, v) ->
      let (a', d1) = walk parent env a in
      let (i', d2) = walk parent env i in
      let (j', d3) = walk parent env j in
      let (v', d4) = walk parent env v in
      (IndexSet2 (a', i', j', v'), d1 @ d2 @ d3 @ d4)
  | Ref e ->
      walk1 parent env (fun e -> Ref e) e
  | Deref e ->
      walk1 parent env (fun e -> Deref e) e
  | RefSet (r, v) ->
      walk2 parent env (fun r v -> RefSet (r, v)) r v
  | Nil -> (Nil, [])
  | Cons (h, t) ->
      walk2 parent env (fun h t -> Cons (h, t)) h t
  | Tuple es ->
      let (es', defs) = walk_list parent env es in
      (Tuple es', defs)
  | Record fields ->
      let pairs =
        List.map (fun (f, e) ->
          let (e', d) = walk parent env e in ((f, e'), d)) fields
      in
      (Record (List.map fst pairs), List.concat_map snd pairs)
  | Field (e, f) ->
      walk1 parent env (fun e -> Field (e, f)) e
  | Region (tr, e) ->
      walk1 parent env (fun e -> Region (tr, e)) e  (* share tr *)
  (* Phase F: closure conversion. Structurally identical to the For
     case above — hoist the lambda's body into a synthetic top-level
     helper taking its free variables as extra (leading) params, and
     replace the occurrence with a call-free reference to that helper
     plus the captured values. Differs from For in exactly one way: a
     lambda is a VALUE (may be stored/returned/passed), not something
     called immediately at its own site, so the replacement is a
     Closure node (which typing reads as TFun(own_params, ret)), not an
     App. (§13.12 F1 sub-decision 3.) *)
  | Lambda (params, body) ->
      let bound_names = S.of_list (List.map fst params) in
      let body_env =
        List.fold_left (fun m (p, t) -> M.add p t m) env params
      in
      let (body', d_inner) = walk parent body_env body in
      let fvs = free_vars bound_names body' in
      let fv_list = capture_list env fvs in
      let synth = fresh_lambda_name parent in
      (* Ref-typed fvs are not in [fv_list] (see [capture_list]); the
         helper body references them by their globally-stable slot
         names. Record them so typing can bind them. *)
      let refs = ref_fvs env fvs in
      if refs <> [] then Hashtbl.replace ref_captures synth refs;
      let helper_params = fv_list @ params in
      let fv_args = List.map (fun (n, _) -> Var n) fv_list in
      (* E4-style optional return annotation: mint an unbound tvar so
         the real Phase 1 typing pass (this helper is NOT
         is_synthetic_name-skipped, unlike a for-helper) infers/checks
         it from body' normally. *)
      let ret =
        (* A variable never stands for unit, so say so here. *)
        let unit_body =
          Desugar.ends_in_unit body'
          || (try Typing.infer_speculative (M.bindings body_env) body' = TUnit
              with Typing.Error _ | Typing.Unify_fail _ -> false) in
        if unit_body then TUnit else TVar (ref None) in
      let helper = Fun (synth, helper_params, ret, body') in
      Hashtbl.replace Typing_core.lambda_defs synth
        { params = helper_params; n_caps = List.length fv_list; ret;
          body = body'; borrowed = refs; group = 0 };
      (Closure (synth, fv_args), d_inner @ [helper])
  | When (g, b) -> walk2 parent env (fun g b -> When (g, b)) g b
  | LetFun (_, fs, e2) -> lift_local parent env fs e2
  | Annot (a, t) -> walk1 parent env (fun a -> Annot (a, t)) a
  | Sugar _ | Apply _ | LetAnd _ ->
      failwith "internal error: surface syntax reached for_lift"
  (* Only ever produced by this walk itself (see above), never present
     in the input program — kept for match exhaustiveness / defensive
     correctness if a Closure ever arrives already-converted. *)
  | Closure (fname, caps) ->
      let (caps', defs) = walk_list parent env caps in
      (Closure (fname, caps'), defs)
  | Match (e, arms) ->
      let (e', d0) = walk parent env e in
      (* Pattern binders enter the env as TInt: under the §12.1 uniform
         representation every ADT field is a scoreboard int (scalar or
         handle), and the env here only feeds For-helper fv capture and
         Let type threading. Precise field types are typing.ml's job. *)
      (* ...except when a for-helper captures a binder: its capture
         param then needs the binder's real type (a bool/list/ADT/tuple
         binder captured as TInt is an "arg type mismatch" at the
         helper call). Type the scrutinee with the same oracle the Let
         arm uses and read the binder types off the pattern (a still-unresolved
         part reads as int); a binder whose typing fails keeps the TInt
         default. *)
      let scrut_ty =
        try
          Some
            (if !stand_ins = [] then Typing.infer (M.bindings env) e
             else own_tvars (Typing.infer_speculative (M.bindings env) e))
        with Typing.Error _ -> None
      in
      let binder_types p =
        match scrut_ty with
        | None -> []
        | Some t ->
            (try
               let binds = Typing_patterns.check_pattern t p in
               List.map (fun (v, t) -> (v, open_tvars t)) binds
             with _ -> [])
      in
      let pairs = List.map (fun (p, body) ->
        let known = binder_types p in
        let env' =
          S.fold (fun v m ->
            M.add v (Option.value (List.assoc_opt v known) ~default:TInt) m)
            (pattern_vars p) env in
        let (body', d) = walk parent env' body in
        ((p, body'), d)) arms
      in
      (Match (e', List.map fst pairs), d0 @ List.concat_map snd pairs)
  | Int _ | Float _ | Bool _ | Str _ | Selector _ | Coord _
  | Command _ | Unit | Var _ -> (e, [])
  | Loc (l, e) ->
      Srcloc.with_loc l (fun () -> walk1 parent env (fun e -> Loc (l, e)) e)

(* See [lifted]. [use_helpers] runs before the walk, so lambdas and loops
   that call a local function see (and capture) its captures, not it. *)
and lift_local parent env fs e2 =
  let names = List.map (fun (n, _, _, _) -> n) fs in
  let is_value =
    let rec uses e =
      match strip_loc e with
      | Var x -> List.mem x names
      | e -> List.exists uses (sub_exprs e) in
    List.exists uses (e2 :: List.map (fun (_, _, _, b) -> b) fs) in
  (* Uses of outer local functions are already replaced in the bodies, so
     their free variables are the group's captures; one list serves all. *)
  let fvs =
    List.fold_left (fun acc (_, ps, _, b) ->
      S.union acc
        (free_vars (S.of_list (names @ List.map fst ps)) b)) S.empty fs in
  let caps = capture_list env fvs in
  let refs = ref_fvs env fvs in
  incr groups;
  let group = !groups in
  List.iter (fun (n, ps, ret, _) ->
    let helper = fresh_local_name parent (Srcloc.user_var n) in
    Hashtbl.replace Typing.fun_sigs helper
      (List.map (fun (_, t) -> stand_in t) (caps @ ps), stand_in ret);
    Hashtbl.replace lifted n { helper; arity = List.length ps; caps }) fs;
  let closed = caps = [] && refs = [] && not is_value in
  let defs =
    List.concat_map (fun (n, ps, ret, body) ->
      let l = Hashtbl.find lifted n in
      let benv = List.fold_left (fun m (p, t) -> M.add p t m) env ps in
      let (body, inner) = walk l.helper benv (use_helpers body) in
      let params = caps @ ps in
      if refs <> [] then Hashtbl.replace ref_captures l.helper refs;
      if not closed then begin
        Hashtbl.replace Typing_core.lambda_parent l.helper parent;
        Hashtbl.replace Typing_core.pending_local l.helper
          { params; n_caps = List.length caps; ret; body; borrowed = refs;
            group }
      end;
      Fun (l.helper, params, ret, body) :: inner) fs in
  let (e2, d2) = walk parent env (use_helpers e2) in
  if closed then (before := !before @ defs; (e2, d2))
  else (e2, defs @ d2)

(* Walk each expression of a list left-to-right, concatenating the
   hoisted defs in traversal order (helper emission order is
   load-bearing — helpers are compiled in source order). *)
and walk_list (parent : string) (env : typ M.t) (es : expr list)
  : expr list * def list =
  let pairs = List.map (walk parent env) es in
  (List.map fst pairs, List.concat_map snd pairs)

(* Structural-arm combinators: walk 1/2/3 children left-to-right with
   explicit sequential [let]s (see the note on [walk]), rebuild with
   [mk], concatenate the hoisted defs in child order. *)
and walk1 parent env mk a =
  let (a', d) = walk parent env a in
  (mk a', d)

and walk2 parent env mk a b =
  let (a', d1) = walk parent env a in
  let (b', d2) = walk parent env b in
  (mk a' b', d1 @ d2)

and walk3 parent env mk a b c =
  let (a', d1) = walk parent env a in
  let (b', d2) = walk parent env b in
  let (c', d3) = walk parent env c in
  (mk a' b' c', d1 @ d2 @ d3)

let local_functions () =
  Hashtbl.fold (fun n l acc -> (n, l.helper, List.length l.caps) :: acc)
    lifted []

let lift_def (d : def) : def list =
  match d with
  | Val _ | TypeDecl _ | RecordDecl _ | TypeAlias _ | TypeRec _ | Do _ -> [d]
  | Fun (name, params, ret, body) ->
      let env =
        List.fold_left (fun m (p, t) -> M.add p t m) M.empty params
      in
      before := [];
      stand_ins := [];
      let (body', extras) = walk name env body in
      !before @ (Fun (name, params, ret, body') :: extras)

let run (prog : program) : program =
  List.concat_map lift_def prog

(* Restart helper numbering and forget captures (language server). *)
let reset () =
  counter := 0;
  Hashtbl.reset ref_captures;
  Hashtbl.reset lifted;
  before := [];
  stand_ins := []
