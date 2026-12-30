(* typing_unify.ml — Phase E Hindley-Milner unification engine
   (§13.10): resolve/unify/zonk, schemes + generalization, and the G4
   decl-side type-parameter substitution. Split from typing.ml in
   refactor step 7; re-exported through the Typing facade. *)
open Ast
open Typing_core

(* ---- Phase E: Hindley-Milner unification engine (§13.10) ------------- *)

(* Destructive tvars: TVar (ref None) = unbound, TVar (ref (Some t)) =
   linked. [resolve] follows the link spine with path compression; it
   returns a typ whose HEAD constructor is never a bound TVar (an
   unbound TVar can still appear, and bound TVars may survive deeper
   inside — use [zonk_default] when a fully-concrete typ is required). *)
(* Undo trail (PRODUCTION_PLAN 1d): while [trailing] is set, every
   write to a tvar (a binding in [unify] or a path compression in
   [resolve]) records the ref's previous contents, so the driver can
   roll back everything a failed def's inference did ([undo_to]).
   Bookkeeping only: it never changes what is bound. *)
let trailing = ref false
let trail : (typ option ref * typ option) list ref = ref []

let set_tvar (r : typ option ref) (v : typ option) : unit =
  if !trailing then trail := (r, !r) :: !trail;
  r := v

let undo_to (mark : (typ option ref * typ option) list) : unit =
  while !trail != mark do
    match !trail with
    | (r, old) :: rest -> r := old; trail := rest
    | [] -> failwith "internal error: typing undo trail underflow"
  done

let rec resolve (t : typ) : typ =
  match t with
  | TVar r ->
      (match !r with
       | Some t' ->
           let t'' = resolve t' in
           if t'' != t' then set_tvar r (Some t'');
           t''
       | None -> t)
  | _ -> t

let fresh_tvar () : typ = TVar (ref None)

(* Stable display names for unbound tvars ('a, 'b, ... then 't26, ...)
   keyed by ref identity, so one error message naming two types renders
   a shared tvar consistently. Compilation reports at most one Error
   per def, so the table never grows meaningfully. *)
let tvar_names : (typ option ref * string) list ref = ref []

let tvar_name (r : typ option ref) : string =
  match List.find_opt (fun (r', _) -> r' == r) !tvar_names with
  | Some (_, n) -> n
  | None ->
      let rec unused i =
        let n =
          if i < 26 then Printf.sprintf "'%c" (Char.chr (Char.code 'a' + i))
          else Printf.sprintf "'t%d" i
        in
        if List.exists (fun (_, n') -> n' = n) !tvar_names then unused (i + 1)
        else n
      in
      let n = unused 0 in
      tvar_names := (r, n) :: !tvar_names;
      n

(* The variable an annotation's ['name] stands for, shown by that name. *)
let named_tvar (name : string) : typ =
  let r = ref None in
  tvar_names := (r, "'" ^ name) :: !tvar_names;
  TVar r

let rec string_of_typ (t : typ) : string =
  let t0 = resolve t in
  match t0 with
  | TInt -> "int"
  | TFloat -> "float"
  | TBool -> "bool"
  | TChar -> "char"
  | TString -> "string"
  | TUnit -> "unit"
  | TSelector -> "selector"
  | TPos -> "pos"
  | TArrStatic (t, n) -> Printf.sprintf "arr[%s, %d]" (string_of_typ t) n
  | TMat (t, m, n) -> Printf.sprintf "mat[%s, %d, %d]" (string_of_typ t) m n
  | TArray t | TRef t ->
      let elt = string_of_typ t in
      (match resolve t with TFun _ -> "(" ^ elt ^ ")" | _ -> elt)
      ^ (match t0 with TRef _ -> " ref" | _ -> " array")
  | TList t -> string_of_typ t ^ " list"
  | TTuple ts ->
      "(" ^ String.concat " * " (List.map string_of_typ ts) ^ ")"
  | TAdt (n, []) -> n
  | TAdt (n, [a]) -> string_of_typ a ^ " " ^ n
  | TAdt (n, args) ->
      "(" ^ String.concat ", " (List.map string_of_typ args) ^ ") " ^ n
  | TVar r -> tvar_name r
  | TParam p -> "'" ^ p
  | TFun (ps, ret) ->
      (* Written as in an annotation: `a -> b -> c` takes two arguments,
         and a function that returns one is `a -> (b -> c)`. *)
      let side t =
        let s = string_of_typ t in
        match resolve t with TFun _ -> "(" ^ s ^ ")" | _ -> s in
      let params = match ps with [] -> [ "unit" ] | ps -> List.map side ps in
      String.concat " -> " (params @ [ side ret ])

let rec occurs (r : typ option ref) (t : typ) : bool =
  match resolve t with
  | TVar r' -> r == r'
  | TList t | TArray t | TRef t | TArrStatic (t, _) | TMat (t, _, _) ->
      occurs r t
  | TTuple ts -> List.exists (occurs r) ts
  | TAdt (_, args) -> List.exists (occurs r) args
  | TFun (ps, ret) -> List.exists (occurs r) ps || occurs r ret
  | TInt | TFloat | TBool | TChar | TString | TUnit | TSelector
  | TPos | TParam _ -> false

exception Unify_fail of typ * typ

(* §13.10 amendment (discovered in E2): a tvar may only bind to a type
   whose runtime value is ONE scoreboard int — TInt/TFloat/TBool, the
   handle types TList/TArray/TTuple/TAdt/TFun/TRef (or another tvar), and
   TUnit, whose slot holds anything because nothing can look at it.
   Binding to TArrStatic/TMat (compile-time storage, and the monomorphize
   template trigger) or TSelector/TPos would let a polymorphic function silently
   miscompile — e.g. a generalized `let pair_up x = (x, 0)` applied to
   a static array would store nothing. Non-uniform params keep requiring
   explicit annotations, exactly as they do today. *)
let tvar_bindable (t : typ) : string option =
  match t with
  | TInt | TFloat | TBool | TChar | TString | TList _ | TArray _ | TTuple _ | TAdt _ | TVar _
  | TFun _ | TUnit | TRef _ -> None
  | TArrStatic _ -> Some "static array"
  | TMat _ -> Some "matrix"
  | TSelector -> Some "selector"
  | TPos -> Some "pos"
  (* G4: unreachable in practice — unify's TParam intercept (below)
     fires before a TVar-binding arm could ever see one. Arm exists
     only because TParam is a new typ constructor (exhaustiveness). *)
  | TParam _ -> Some "type parameter"

(* The types of code that is never reached (`assert false`). Unlike other
   variables, one may stand for unit too: no value is ever produced. *)
let unreached : typ option ref list ref = ref []

let rec unify (t1 : typ) (t2 : typ) : unit =
  let t1 = resolve t1 and t2 = resolve t2 in
  match t1, t2 with
  (* G4: a decl-side type param must always be substituted away (by
     instantiate_ctor / subst_typarams, §13.11 decision 6) before
     reaching unify. Intercept BEFORE the generic TVar arm below so a
     TVar-vs-TParam pairing doesn't silently destructive-bind. *)
  | TParam p, _ | _, TParam p ->
      raise (Error (Printf.sprintf
        "internal error: unsubstituted type parameter '%s reached \
         unification — this is a compiler bug" p))
  | TVar r1, TVar r2 when r1 == r2 -> ()
  | (TVar r, TUnit | TUnit, TVar r) when List.memq r !unreached ->
      set_tvar r (Some TUnit)
  (* The general variable stays, with its restriction. *)
  | (TVar s as t), TVar r when List.memq r !unreached
                               && not (List.memq s !unreached) ->
      set_tvar r (Some t)
  | TVar r, t | t, TVar r ->
      if occurs r t then
        raise (Error (Printf.sprintf
          "occurs check failed: the type variable %s occurs inside %s — \
           cannot construct an infinite type (a value cannot contain \
           itself, e.g. `x :: x`)"
          (tvar_name r) (string_of_typ t)));
      (match tvar_bindable t with
       | Some kind ->
           raise (Error (Printf.sprintf
             "cannot infer a polymorphic type for a %s value — type \
              variables range over single-scoreboard-int values \
              (int/float/bool/list/tuple/ADT); annotate the parameter \
              explicitly" kind))
       | None -> ());
      set_tvar r (Some t)
  | TInt, TInt | TFloat, TFloat | TBool, TBool | TUnit, TUnit
  | TChar, TChar | TString, TString
  | TSelector, TSelector | TPos, TPos -> ()
  | TList a, TList b -> unify a b
  | TArray a, TArray b -> unify a b
  | TRef a, TRef b -> unify a b
  | TArrStatic (a, n), TArrStatic (b, m) when n = m -> unify a b
  | TMat (a, r1, c1), TMat (b, r2, c2) when r1 = r2 && c1 = c2 -> unify a b
  | TTuple xs, TTuple ys when List.length xs = List.length ys ->
      List.iter2 unify xs ys
  | TAdt (a, args_a), TAdt (b, args_b)
    when a = b && List.length args_a = List.length args_b ->
      List.iter2 unify args_a args_b
  | TFun (p1, r1), TFun (p2, r2) when List.length p1 = List.length p2 ->
      List.iter2 unify p1 p2; unify r1 r2
  (* [unit -> t] has no parameters, but ['a -> t] at 'a = unit has one.
     They are the same type: a call through a closure may stage an
     argument that is not read, or leave out one that is, since the
     content of a unit slot never matters. *)
  | TFun ([a], r1), TFun ([], r2) | TFun ([], r1), TFun ([a], r2) ->
      unify a TUnit; unify r1 r2
  | _ -> raise (Unify_fail (t1, t2))

(* Unify with a legacy error message: every type check that predates
   Phase E keeps its exact error string by routing through this. *)
let unify_msg (t1 : typ) (t2 : typ) (msg : string) : unit =
  try unify t1 t2 with Unify_fail _ ->
    (* Report the two whole types (the failing inner pair can be a
       sub-component). By convention [t1] is the inferred type, [t2]
       the expected one. *)
    raise (Error (Printf.sprintf "%s (got %s, expected %s)" msg
                    (string_of_typ (resolve t1)) (string_of_typ (resolve t2))))

(* [t] is written as [annot] by the user, which decides even where
   inference may not: an open type can be unit if it says so. *)
let unify_annot (t : typ) (annot : typ) (msg : string) : unit =
  match resolve t, resolve annot with
  | TVar r, TUnit -> set_tvar r (Some TUnit)
  | _ -> unify_msg t annot msg

(* For checks where NEITHER side is "the expected type" (the two
   operands of a binop, the two branches of an if, two match arms):
   name both sides instead of calling one of them "expected".
   Unifies in the same (t1, t2) order as [unify_msg]. *)
let unify_pair (t1 : typ) (t2 : typ) (msg : string)
    ((n1, n2) : string * string) : unit =
  try unify t1 t2 with Unify_fail _ ->
    raise (Error (Printf.sprintf "%s (%s: %s, %s: %s)" msg
                    n1 (string_of_typ (resolve t1))
                    n2 (string_of_typ (resolve t2))))

(* Fully resolve a typ, binding any still-unbound tvar to TInt
   (§13.10 decision 5 — sound under §13.1 uniform representation).
   This is the knormal-boundary zonk (E6) and the Region typ-ref
   writer; the result contains no TVar at any depth. *)
let rec zonk_default (t : typ) : typ =
  match resolve t with
  | TVar r -> set_tvar r (Some TInt); TInt
  | TList t -> TList (zonk_default t)
  | TArray t -> TArray (zonk_default t)
  | TRef t -> TRef (zonk_default t)
  | TArrStatic (t, n) -> TArrStatic (zonk_default t, n)
  | TMat (t, m, n) -> TMat (zonk_default t, m, n)
  | TTuple ts -> TTuple (List.map zonk_default ts)
  | TAdt (n, args) -> TAdt (n, List.map zonk_default args)
  | TFun (ps, ret) -> TFun (List.map zonk_default ps, zonk_default ret)
  | (TInt | TFloat | TBool | TChar | TString | TUnit | TSelector
  | TPos | TParam _) as t -> t

(* Like [zonk_default] but leaves unbound tvars in place (shared, not
   copied or defaulted): a snapshot of what a typ currently resolves to,
   independent of the bindings an [undo_to] is about to roll back. *)
let rec zonk_keep (t : typ) : typ =
  match resolve t with
  | TVar _ as v -> v
  | TList t -> TList (zonk_keep t)
  | TArray t -> TArray (zonk_keep t)
  | TRef t -> TRef (zonk_keep t)
  | TArrStatic (t, n) -> TArrStatic (zonk_keep t, n)
  | TMat (t, m, n) -> TMat (zonk_keep t, m, n)
  | TTuple ts -> TTuple (List.map zonk_keep ts)
  | TAdt (n, args) -> TAdt (n, List.map zonk_keep args)
  | TFun (ps, ret) -> TFun (List.map zonk_keep ps, zonk_keep ret)
  | (TInt | TFloat | TBool | TChar | TString | TUnit | TSelector
  | TPos | TParam _) as t -> t

(* ---- Schemes (§13.10 decision 2: env-side, typ stays scheme-free) --- *)

type scheme = { qvars : typ option ref list; sbody : typ }

let mono (t : typ) : scheme = { qvars = []; sbody = t }

(* Copy a typ, substituting fresh tvars for the quantified refs in
   [mapping]. Resolving first means a qvar that got destructively
   bound AFTER generalization (a forward call constraining a later
   def, §13.10 decision 7) transparently copies as its resolved type. *)
let rec copy_with (mapping : (typ option ref * typ) list) (t : typ) : typ =
  match resolve t with
  | TVar r ->
      (match List.find_opt (fun (q, _) -> q == r) mapping with
       | Some (_, f) -> f
       | None -> TVar r)
  | TList t -> TList (copy_with mapping t)
  | TArray t -> TArray (copy_with mapping t)
  | TRef t -> TRef (copy_with mapping t)
  | TArrStatic (t, n) -> TArrStatic (copy_with mapping t, n)
  | TMat (t, m, n) -> TMat (copy_with mapping t, m, n)
  | TTuple ts -> TTuple (List.map (copy_with mapping) ts)
  | TAdt (n, args) -> TAdt (n, List.map (copy_with mapping) args)
  | TFun (ps, ret) ->
      TFun (List.map (copy_with mapping) ps, copy_with mapping ret)
  | (TInt | TFloat | TBool | TChar | TString | TUnit | TSelector
  | TPos | TParam _) as t -> t

let instantiate (s : scheme) : typ =
  match s.qvars with
  | [] -> s.sbody
  | qs ->
      let mapping = List.map (fun q -> (q, fresh_tvar ())) qs in
      copy_with mapping s.sbody

(* ---- G4: decl-side type-parameter substitution (§13.11 decision 6) -- *)

(* Structurally identical recursion to [copy_with], but keyed by
   string NAME (a decl's own 'a/'b binders) rather than TVar ref
   physical identity — a genuinely separate substitution axis, not a
   variant of copy_with. Used to instantiate a ctor's raw (TParam-
   bearing) field types at every application/pattern/Maranget site. A
   name absent from [mapping] is left unchanged (should not happen —
   registration validates every TParam in a decl's fields is one of
   its own declared params — but this stays total rather than
   partial). *)
let rec subst_typarams (mapping : (string * typ) list) (t : typ) : typ =
  match t with
  | TParam p ->
      (match List.assoc_opt p mapping with Some ty -> ty | None -> t)
  | TList t -> TList (subst_typarams mapping t)
  | TArray t -> TArray (subst_typarams mapping t)
  | TRef t -> TRef (subst_typarams mapping t)
  | TArrStatic (t, n) -> TArrStatic (subst_typarams mapping t, n)
  | TMat (t, m, n) -> TMat (subst_typarams mapping t, m, n)
  | TTuple ts -> TTuple (List.map (subst_typarams mapping) ts)
  | TAdt (n, args) -> TAdt (n, List.map (subst_typarams mapping) args)
  | TFun (ps, ret) ->
      TFun (List.map (subst_typarams mapping) ps, subst_typarams mapping ret)
  | TInt | TFloat | TBool | TChar | TString | TUnit | TSelector
  | TPos | TVar _ -> t

(* A declared type applied to fresh variables. *)
let fresh_instance (name : string) : typ =
  TAdt (name, List.map (fun _ -> fresh_tvar ())
                (Option.value (type_params name) ~default:[]))

(* The fields of record type [name], in declaration order, for a value of
   type [TAdt (name, args)]. *)
let record_fields_at (name : string) (args : typ list) : (string * typ) list =
  let (params, fields) = Hashtbl.find record_decls name in
  if params = [] then fields
  else
    let m = List.combine params args in
    List.map (fun (f, t) -> (f, subst_typarams m t)) fields

(* ---- E3: generalization (scan-the-env, §13.10 decision 1) ----------- *)

(* Unbound tvar refs reachable from [t], deduped by ref identity. *)
let rec free_tvars (acc : typ option ref list) (t : typ)
    : typ option ref list =
  match resolve t with
  | TVar r -> if List.exists (fun r' -> r' == r) acc then acc else r :: acc
  | TList t | TArray t | TRef t | TArrStatic (t, _) | TMat (t, _, _) ->
      free_tvars acc t
  | TTuple ts -> List.fold_left free_tvars acc ts
  | TAdt (_, args) -> List.fold_left free_tvars acc args
  | TFun (ps, ret) -> List.fold_left free_tvars acc (ret :: ps)
  | TInt | TFloat | TBool | TChar | TString | TUnit | TSelector
  | TPos | TParam _ -> acc

let scheme_free_tvars (acc : typ option ref list) (s : scheme)
    : typ option ref list =
  List.fold_left (fun acc r ->
    if List.exists (fun q -> q == r) s.qvars then acc
    else if List.exists (fun r' -> r' == r) acc then acc
    else r :: acc) acc (free_tvars [] s.sbody)

(* Tvars free in the GLOBAL tables (fun_sigs entries other than
   [except], plus global_vals). A tvar shared with another function's
   still-uninferred signature must not be quantified — the constraint
   linking the two defs would silently evaporate at instantiation. *)
let global_free_tvars ~(except : string) () : typ option ref list =
  let acc =
    (* A helper lifted (possibly through nested ones) out of [except]
       only shares tvars with it via its captures, and is used only
       inside it. A lambda is typed after [except], which is then
       generalized again (type_fun_def). *)
    let rec lifted_lambda_of n =
      match Hashtbl.find_opt lambda_parent n with
      | Some p -> p = except || lifted_lambda_of p
      | None -> false
    in
    Hashtbl.fold (fun name (params, ret) acc ->
      if name = except || lifted_lambda_of name then acc
      else List.fold_left free_tvars acc (ret :: params))
      fun_sigs []
  in
  Hashtbl.fold (fun _ t acc -> free_tvars acc t) global_vals acc

(* §13.10 decision 3: only syntactic values generalize. *)
let rec is_value (e : expr) : bool =
  match e with
  | Int _ | Float _ | Bool _ | Char _ | Str _ | Unit | Nil | Var _ -> true
  | Loc (_, e) | Annot (e, _) -> is_value e
  | Tuple es -> List.for_all is_value es
  (* A ref, an array and a record with a mutable field are not: each has
     one type of content, whatever its uses. *)
  | Record fs ->
      List.for_all (fun (f, e) ->
        is_value e
        && (match Hashtbl.find_opt record_fields f with
            | Some (owner, _, _) ->
                not (List.mem_assoc owner !mutable_fields)
            | None -> true)) fs
  | Array [] -> true
  | Cons (h, t) -> is_value h && is_value t
  | App (f, args) when Hashtbl.mem ctor_info f -> List.for_all is_value args
  (* A lambda; only the second attempt has typed its body by then. *)
  | Closure _ -> !general
  | _ -> false

(* The variables of [ts] that are not in [outside]. *)
let quantify ~(outside : typ option ref list) (ts : typ list)
    : typ option ref list =
  List.filter (fun r -> not (List.memq r outside))
    (List.fold_left free_tvars [] ts)

let generalize (env : (string * scheme) list) (name : string) (t : typ)
    : scheme =
  let outside =
    List.fold_left (fun acc (_, s) -> scheme_free_tvars acc s)
      (global_free_tvars ~except:name ()) env
  in
  let qs =
    List.filter (fun r -> not (List.exists (fun r' -> r' == r) outside))
      (free_tvars [] t)
  in
  { qvars = qs; sbody = t }

(* ---- E3/E4: generalized function signatures -------------------------- *)

(* name -> (qvars, param typs, return typ). Populated by
   [generalize_fun] right after a def's body is inferred; consulted by
   the App rule BEFORE fun_sigs (a hit here instantiates fresh tvars
   per call site; a miss falls back to the raw monotype in fun_sigs —
   which is exactly what self-recursion and forward calls want,
   §13.10 decision 7). *)
let fun_schemes
    : (string, typ option ref list * typ list * typ) Hashtbl.t =
  Hashtbl.create 16

let generalize_fun (name : string) (params : typ list) (ret : typ) : unit =
  let outside = global_free_tvars ~except:name () in
  let free = List.fold_left free_tvars [] (ret :: params) in
  let qs =
    List.filter (fun r -> not (List.exists (fun r' -> r' == r) outside))
      free
  in
  Hashtbl.replace fun_schemes name (qs, params, ret)

let instantiate_fun (qs, params, ret) : typ list * typ =
  if qs = [] then (params, ret)
  else begin
    let mapping = List.map (fun q -> (q, fresh_tvar ())) qs in
    (List.map (copy_with mapping) params, copy_with mapping ret)
  end

(* Forget generalized schemes and tvar display names (re-analysis in
   one process; see Typing.reset). *)
let reset_state () : unit =
  tvar_names := [];
  trailing := false;
  trail := [];
  unreached := [];
  Hashtbl.reset fun_schemes
