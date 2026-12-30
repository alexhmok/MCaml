(* typing_infer.ml — the unification-based [infer] walk, its public
   (string * typ) list wrapper, and the per-def driver [type_fun_def].
   Split from typing.ml in refactor step 7; re-exported through the
   Typing facade. *)
open Ast
open Typing_core
open Typing_unify
open Typing_patterns

(* Match phase 2 (see the [Match] arm in [infer]) — redundancy: arm k
   must match some value the unguarded arms 0..k-1 miss, and so must
   each alternative of an or-pattern. [arms]: pattern, has a guard. *)
let check_match_redundancy (tscrut : typ) (arms : (pattern * bool) list)
    : unit =
  ignore
    (List.fold_left (fun (i, prev) (p, guarded) ->
       let rows = matrix_rows p in
       let seen =
         List.fold_left (fun seen row ->
           match useful [tscrut] (List.rev seen) row with
           | Some _ -> row :: seen
           | None when List.length rows = 1 ->
               raise (Error (Printf.sprintf
                 "match arm %d (%s) is unreachable — the arms \
                  before it already match everything it matches"
                 (i + 1) (string_of_pattern p)))
           | None ->
               raise (Error (Printf.sprintf
                 "in match arm %d, the alternative %s is unreachable — \
                  what comes before it already matches everything it matches"
                 (i + 1) (string_of_pattern (List.hd row))))) prev rows in
       (* A guard may fail, so its arm hides nothing below it. *)
       (i + 1, if guarded then prev else seen)) (0, []) arms)

(* Match phase 3 — exhaustiveness: a wildcard useful against all arms
   means some value falls through — report a concrete witness. *)
let check_match_exhaustive ~(guards : bool) (tscrut : typ)
    (rows : pattern list list) : unit =
  match useful [tscrut] rows [PWild] with
  | Some (w :: _) ->
      raise (Error (Printf.sprintf
        "match is not exhaustive — example of an unmatched value: %s%s"
        (string_of_pattern w)
        (if guards then " (an arm with `when` does not count: its guard \
                         may be false)" else "")))
  | Some [] ->
      raise (Error "match is not exhaustive")
  | None -> ()

(* The (name, arity) pairs [infer_builtin_app] handles. Purely
   syntactic, so it is safe as a match guard in [infer] — the
   effectful typing work (unification mutates tvars) runs exactly
   once, in the helper. A builtin name applied at any other arity
   falls through to the generic App cascade, exactly as the
   individual per-arity arms did. *)
let is_builtin_app (f : string) (args : expr list) : bool =
  match f, args with
  | "is_nil", [_] | "to_float", [_] | "to_int", [_]
  | "raw_of_float", [_] | "float_of_raw", [_]
  | "Array.make", [_; _] | "Array.get", [_; _] | "Array.set", [_; _; _]
  | "Array.length", [_]
  | "head", [_] | "tail", [_] | "__not", [_] -> true
  | f, [] when f = Assertion.absurd -> true
  | f, _ ->
      Builtins.is_format f || Builtins.arity f = Some (List.length args)

(* `x < y` and the like work on these types. For others the operands'
   type must be known by the time the comparison is typed: one that is not
   is taken to be int. The caller notes the result in the program
   (partial_app.ml, [compared]), overwriting what an earlier attempt or
   for_lift's oracle put there. *)
let comparable (t : typ) : typ =
  match resolve t with
  | (TInt | TFloat | TBool | TChar | TString) as t -> t
  | TVar _ ->
      Hashtbl.replace compares_unknown !current_fun ();
      unify_msg t TInt "Type mismatch in binary operation";
      TInt
  | t -> raise (Error (Printf.sprintf
           "Type mismatch in binary operation (operands are %s)%s"
           (string_of_typ t)
           (match t with
            | TUnit | TSelector | TPos | TArrStatic _ | TMat _ -> ""
            | _ -> ": only int, float, bool, char and string values can be \
                    compared")))

let in_fun name f =
  let outer = !current_fun in
  current_fun := name;
  Fun.protect f ~finally:(fun () -> current_fun := outer)

(* ---- generalizing inside a definition (second attempt only) ----------

   Typing_program types a program as described at [type_fun_def] first.
   If that fails it sets [general] and tries again, typing definitions
   after the ones they use. Then a local function gets a scheme as soon
   as its body is typed, before its first call is, and so does a lambda
   bound by `let`.

   A scheme may quantify a variable only if nothing outside the function
   can still constrain it ([free_outside]): not the variables in scope
   where it is used, nor those in scope around the helpers being typed
   ([outer]), nor the signature of any function whose body is not
   completely typed ([typed] lists the ones that are). The body of a
   lambda is typed later than the expression it is in, so before
   generalizing, [settle] types the lambdas met since [mark]. *)

let typed : (string, unit) Hashtbl.t = Hashtbl.create 16
let outer : (string * scheme) list list ref = ref []

(* Lambdas whose bodies wait, newest first, with the scopes around each. *)
let deferred : (string * (string * scheme) list list) list ref = ref []

(* Groups of local functions being typed, and their members so far. *)
let active : (int * string list ref) list ref = ref []

let free_outside (env : (string * scheme) list) : typ option ref list =
  let scope acc env =
    List.fold_left (fun acc (_, s) -> scheme_free_tvars acc s) acc env in
  let acc = List.fold_left scope [] (env :: !outer) in
  Hashtbl.fold (fun f (ps, r) acc ->
    if Hashtbl.mem typed f then acc
    else List.fold_left free_tvars acc (r :: ps)) fun_sigs acc

(* Run [f] with other enclosing scopes and groups. *)
let within ~scopes ~groups f =
  let o = !outer and a = !active in
  outer := scopes;
  active := groups;
  Fun.protect f ~finally:(fun () -> outer := o; active := a)

(* The types under which lifted helpers borrow ref [x] are the type of [x]. *)
let tie_borrowed (x : string) (t : typ) : unit =
  List.iter (fun b ->
    unify_msg b t (Printf.sprintf "internal error: captured ref %s" x))
    (Hashtbl.find_all borrowed_refs x)

(* A builtin named without its arguments [ps]. *)
let not_a_value f ps =
  raise (Error (Printf.sprintf
    "%s is built in, not a value: write `fun %s -> %s %s`" f ps f ps))

(* The body of [f] has type [tbody], not the return type [ret]. *)
let bad_result f ret tbody =
  raise (Error (
    match Hashtbl.find_opt lambda_parent f with
    | Some _ when not (Hashtbl.mem shown_as f) ->
        (* A lambda declares no return type: the expected one comes
           from where the lambda is used (e.g. a HOF parameter
           called as a condition). *)
        Printf.sprintf
          "this lambda (in '%s') returns %s, but where it is used a \
           function returning %s is expected"
          (Srcloc.user_fun f) (string_of_typ tbody) (string_of_typ ret)
    | _ ->
        Printf.sprintf
          "fun %s: declared return type %s does not match body type %s"
          (shown f) (string_of_typ ret) (string_of_typ tbody)))

(* Phase E: [infer] is unification-based. The env maps name -> scheme
   (§13.10 decision 2); a public wrapper below restores the historical
   (string * typ) list signature for main.ml / for_lift call sites.
   Every pre-Phase-E type check routes through [unify_msg] with its
   original error string. *)
let rec infer env e =
  (* Check [e] against [t]; a mismatch is reported at [e] itself. *)
  let unify_at env e t msg =
    let te = infer env e in
    at_expr e (fun () -> unify_msg te t msg) in
  match e with
  | Loc (l, e) -> Srcloc.with_loc l (fun () -> infer env e)
  | Annot (e, t) ->
      let te = infer env e in
      at_expr e (fun () ->
        unify_annot te t
          (if t = TUnit then "this must be of type unit"
           else "the value does not have the type it is given"));
      t
  | Int _ -> TInt
  | Float _ -> TFloat
    (* Phase N / N1: Float literals now have a real type. The Q16.16
       encoding (x *. 65536 → int) lands in N4; arithmetic arms land
       in N5. Under §12.1 both TInt and TFloat are 32-bit signed
       scoreboard ints at runtime, so codegen is type-erased. *)
  | Bool _ -> TBool
  | Char _ -> TChar
  | Str _ -> TString
  | Var x ->
      Srcloc.at_name x @@ fun () ->
      (match List.assoc_opt x env with
       | Some s -> instantiate s
       | None ->
         (* Phase G: fall back to global val env before erroring. *)
         (match Hashtbl.find_opt global_vals x with
          | Some ty -> ty
          | None ->
              (* Phase D: a bare Capitalized name is a nullary ctor
                 (the parser emits Var for it — no dedicated node). *)
              (match Hashtbl.find_opt ctor_info x with
               | Some (adt, [], _) ->
                   (* G4: even a nullary ctor's owner may be
                      parameterized (`None : 'a option`) — mint fresh
                      args per mention (§13.11 decision 6). *)
                   let (params, _) = Hashtbl.find adt_decls adt in
                   TAdt (adt, List.map (fun _ -> fresh_tvar ()) params)
               | Some (_, fields, _) ->
                   raise (Error (Printf.sprintf
                     "constructor %s expects %d argument(s): write %s(...)"
                     x (List.length fields) x))
               | None ->
                   (match x with
                    | "Array.length" -> not_a_value x "a"
                    | "Array.make" -> not_a_value x "n x"
                    | "Array.get" -> not_a_value x "a i"
                    | "Array.set" -> not_a_value x "a i v"
                    | _ -> raise (Error ("Undefined variable: " ^ x))))))

  | Selector _ -> TSelector
  | Coord _ -> TPos
  | Command _ -> TUnit
  
  | BinOp ((Eq | Neq | Lt | Gt | Leq | Geq), e1, e2) ->
      compared env e1 e2 "Type mismatch in binary operation"
        ("left operand", "right operand");
      TBool

  | BinOp (op, e1, e2) ->
      let t1 = infer env e1 in
      let t2 = infer env e2 in
      (match op with
       | Add | Sub | Mult | Div | Mod ->
           (* OCaml-style split: plain operators are int-only. Float
              arithmetic goes through the dotted operators (+. -. *. /.)
              below — mixing them is a type error, not silent coercion. *)
           unify_pair t1 t2 "Type mismatch in binary operation"
             ("left operand", "right operand");
           (match resolve t1 with
            | TInt -> TInt
            | TFloat ->
                raise (Error "`+`/`-`/`*`/`/`/`%` are int-only; \
                              use `+.`/`-.`/`*.`/`/.` for float arithmetic")
            | TVar _ ->
                (* §13.10 decision 5: two unconstrained operands default
                   to int eagerly (OCaml-compatible `+`). *)
                unify_msg t1 TInt "Type mismatch in binary operation";
                TInt
            | t -> raise (Error (Printf.sprintf
                     "Type mismatch in binary operation (operands are %s)%s"
                     (string_of_typ t)
                     (if t = TString && op = Add
                      then ": strings are joined with `^`" else ""))))
       | FAdd | FSub | FMult | FDiv ->
           (* Phase N / N5: FAdd/FSub are scalar-identical to Add/Sub on
              Q16.16 encoding — (x*65536 + y*65536) = (x+y)*65536 — but
              still type-checked as their own arm so `+.`/`-.` reject int
              operands exactly as `+`/`-` reject float ones. FMult/FDiv
              lower to the multi-command pre-shift/scale-up sequences in
              codegen_helpers.ml. *)
           unify_pair t1 t2 "Type mismatch in binary operation"
             ("left operand", "right operand");
           (match resolve t1 with
            | TFloat -> TFloat
            | TVar _ ->
                unify_msg t1 TFloat "Type mismatch in binary operation";
                TFloat
            | _ ->
                raise (Error "`+.`/`-.`/`*.`/`/.` are float-only; \
                              use `+`/`-`/`*`/`/` for int arithmetic"))
       | Eq | Neq | Lt | Gt | Leq | Geq -> assert false
       | And | Or ->
           at_expr e1 (fun () ->
             unify_msg t1 TBool "Type mismatch in binary operation");
           at_expr e2 (fun () ->
             unify_msg t2 TBool "Type mismatch in binary operation");
           TBool)

  | Let (x, e1, e2) ->
      let mark = !deferred in
      let t1 = infer env e1 in
      (* E3: syntactic values generalize (§13.10 decision 3); expansive
         RHSes — `ref e` above all — stay monomorphic. *)
      let s1 =
        if not (is_value e1) then mono t1
        else if !general then begin
          settle mark;
          { qvars = quantify ~outside:(free_outside env) [t1]; sbody = t1 }
        end
        else generalize env x t1 in
      bound x t1;
      tie_borrowed x t1;
      infer ((x, s1) :: env) e2

  | If (cond, e1, e2) ->
      unify_at env cond TBool "If condition must be Bool";
      let t1 = infer env e1 in
      let t2 = infer env e2 in
      unify_pair t1 t2 "If branches must have same type"
        ("then branch", "else branch");
      t1

  | Seq (e1, e2) ->
      let _ = infer env e1 in
      infer env e2

  (* Builtin applications (Phase B lists, Phase N conversions, Phase A
     dyn-arrays) — bodies in [infer_builtin_app] below. Must stay ahead
     of the value-application / ctor / global-function cascade. *)
  | App (f, args) when is_builtin_app f args ->
      infer_builtin_app env f args

  (* Phase F: value application — calling a local var/param bound to a
     TFun value (a HOF's own function-typed parameter, or a let-bound
     lambda alias, reached through zero or more aliases per §13.12
     decision 2). Must be checked before the ctor_info/global-function
     cascade below: ctor names are always Capitalized (so a lowercase
     local binder can never collide with one) and a local binding
     shadows any same-named global by construction — alpha.ml renames
     the App callee to the local's alpha-renamed name whenever it
     resolves as a local binder, so this lookup only ever fires for a
     genuine local. instantiate is pure (mints fresh tvars, no
     destructive mutation), so calling it twice here is safe, just
     slightly wasteful. *)
  | App (f, args) when
      (match List.assoc_opt f env with
       | Some s -> (match resolve (instantiate s) with
                    | TFun _ -> true | _ -> false)
       | None -> false) ->
      (match resolve (instantiate (List.assoc f env)) with
       | TFun ([], ret_type) when List.length args = 1 ->
           unify_at env (List.hd args) TUnit (Printf.sprintf
             "App %s: argument type mismatch" (Srcloc.user_var f));
           ret_type
       | TFun ([p], ret_type) when args = [] ->
           unify_msg TUnit p (Printf.sprintf
             "App %s: argument type mismatch" (Srcloc.user_var f));
           ret_type
       | TFun (param_types, ret_type) ->
           if List.length args <> List.length param_types then
             raise (Error (Printf.sprintf
               "App %s: expected %d argument(s), got %d"
               (Srcloc.user_var f)
               (List.length param_types) (List.length args)));
           List.iter2 (fun a pt ->
             unify_at env a pt (Printf.sprintf
               "App %s: argument type mismatch" (Srcloc.user_var f)))
             args param_types;
           ret_type
       | _ -> assert false)

  (* PRODUCTION_PLAN 2a: a local not (yet) known to be a function —
     e.g. an unannotated HOF parameter. Its type is an unsolved tvar:
     infer the arrow by unifying it with TFun(fresh args, fresh ret), so
     the call's result type, the argument types and the parameter's own
     type are all solved by HM (and zonk hands knormal a TFun param, which
     seeds its closure_env). A local of any other type is not callable.
     This used to fall back to TInt, which mistyped e.g. a bool-returning
     function argument as int.
     Only once build_sigs has run: for_lift's pre-build_sigs oracle
     types let-RHSs in an imprecise env (match binders as int, calls to
     unannotated functions as int), and unifying here would permanently
     bind the parameter's shared tvar to a wrong arrow. The oracle keeps
     the TInt fallback below, as before. *)
  | App (f, args) when !sigs_complete && List.mem_assoc f env ->
      let t = instantiate (List.assoc f env) in
      (match resolve t with
       | TVar _ ->
           let ps = List.map (fun _ -> fresh_tvar ()) args in
           let r = fresh_tvar () in
           unify t (TFun (ps, r));
           List.iter2 (fun a pt ->
             unify_at env a pt (Printf.sprintf
               "App %s: argument type mismatch" (Srcloc.user_var f))) args ps;
           r
       | TArray _ | TArrStatic _ | TMat _
         when List.exists (fun a -> match strip_loc a with
           | Cons _ -> true | _ -> false) args ->
           raise (Error (Printf.sprintf
             "'%s' is an array: an element is written %s.(i), and m.(i).(j) \
              in a matrix" (Srcloc.user_var f) (Srcloc.user_var f)))
       | other when Hashtbl.mem shown_as f ->
           raise (Error (Printf.sprintf
             "too many arguments: %s has type %s, which is not a function"
             (shown f) (string_of_typ other)))
       | other ->
           raise (Error (Printf.sprintf
             "'%s' is not a function, it has type %s, so it cannot be \
              called" (Srcloc.user_var f) (string_of_typ other))))

  (* Phase D: constructor application. Ctors are Capitalized and
     top-level fun names are validated lowercase (alpha.ml), so this
     guard can't shadow a real function. *)
  | App (f, args) when Hashtbl.mem ctor_info f ->
      let (adt, raw_fields, _) = Hashtbl.find ctor_info f in
      (* G4: instantiate — fresh tvars per the owner's declared params,
         substituted into the raw (TParam-bearing) field types before
         unifying each argument (§13.11 decision 6; mirrors E4b's
         Nil/Cons fresh-tvar-then-unify shape). *)
      let (params, _) = Hashtbl.find adt_decls adt in
      let fresh = List.map (fun _ -> fresh_tvar ()) params in
      let fields =
        List.map (subst_typarams (List.combine params fresh)) raw_fields
      in
      if List.length args <> List.length fields then
        raise (Error (Printf.sprintf
          "constructor %s expects %d argument(s), got %d"
          f (List.length fields) (List.length args)));
      List.iter2 (fun a ft ->
        unify_at env a ft (Printf.sprintf
          "constructor %s: argument type mismatch" f)) args fields;
      TAdt (adt, fresh)

  | App (f, args) ->
      (* E3: generalized signature first (fresh instantiation per call
         site); raw monotype second (self-recursion + forward calls,
         §13.10 decision 7); TInt fallback last (synthesized helpers,
         unchanged since Phase 1). *)
      if !general then type_local env f args;
      let sig_opt =
        match Hashtbl.find_opt fun_schemes f with
        | Some fs -> Some (instantiate_fun fs)
        | None -> Hashtbl.find_opt fun_sigs f
      in
      (match sig_opt with
       | Some (param_types, ret_type) ->
           let arg_types = List.map (infer env) args in
           if List.length arg_types <> List.length param_types then
             raise (Error (Printf.sprintf
               "App %s: expected %d args, got %d" (shown f)
               (List.length param_types) (List.length arg_types)));
           List.iter2 (fun (arg, at) pt ->
             try unify at pt
             with Unify_fail (a, b) ->
               (* Legacy prefix preserved; the unify pair is appended
                  for E8 diagnostic quality. *)
               at_expr arg (fun () -> raise (Error (Printf.sprintf
                 "App %s: arg type mismatch (cannot unify %s with %s)%s%s"
                 (shown f) (string_of_typ a) (string_of_typ b)
                 (match a, param_types with
                  | TTuple ts, _ :: _ :: _
                    when List.length ts = List.length param_types ->
                      Printf.sprintf
                        ": %s takes %d arguments, written `%s a b`; `(a, b)` \
                         is one tuple" (shown f) (List.length ts) (shown f)
                  | _ -> "")
                 (if resolve pt = TInt && Hashtbl.mem compares_unknown f then
                    Printf.sprintf
                      ": %s compares values whose type is not known in it, \
                       which makes them int. Give its parameters a type: \
                       `(x : %s)`" (shown f) (string_of_typ at)
                  else ""))))
           ) (List.combine args arg_types) param_types;
           type_pending f;
           type_loop env f;
           ret_type
       | None when !sigs_complete && not (List.mem_assoc f env) ->
           (* Every top-level function is registered by now, and [f]
              is no local either: nothing can define it. Builtins
              reach here only at a wrong arity (the guarded arm above
              admits exactly their legal ones). *)
           let builtin_arity = function
             | "is_nil" | "to_float" | "to_int" | "raw_of_float"
             | "float_of_raw" | "head" | "tail" | "not" | "Array.length" -> Some 1
             | "Array.make" | "Array.get" -> Some 2
             | "Array.set" -> Some 3
             | f -> Builtins.arity f
           in
           (match builtin_arity f with
            | Some n ->
                raise (Error (Printf.sprintf
                  "builtin %s expects %d argument(s), got %d"
                  (Builtins.shown f) n (List.length args)))
            | None ->
                raise (Error (Printf.sprintf "unbound function '%s'" f)))
       | None ->
           (* Pre-build_sigs oracle call (for_lift): the function table
              is not built yet and locals are not unified (see the
              local-call arm above), so fall back. *)
           List.iter (fun a -> let _ = infer env a in ()) args;
           TInt)

  | Array elems ->
      (match elems with
       | [] -> TArrStatic (TInt, 0)
       | _ ->
           (* Static array literals stay equality-checked on resolved
              types: their element types are always literal-concrete
              (ints, floats, nested rows), never tvars. *)
           let ts = List.map (fun e -> resolve (infer env e)) elems in
           (* ...except an element whose type is still a variable: a
              local closure's call result (lambda helpers carry an
              unresolved return type until their own typing) or a
              binder of an unconstrained `[]` scrutinee. Pin such
              elements to the literal's scalar element type — the first
              resolved one, int by default — instead of rejecting a
              well-typed literal. *)
           let ts =
             if not (List.exists (function TVar _ -> true | _ -> false) ts)
             then ts
             else
               let target =
                 match List.find_opt (function TVar _ -> false | _ -> true) ts with
                 | Some (TFloat as t) -> t
                 | _ -> TInt
               in
               List.map (fun t ->
                 match t with
                 | TVar _ -> unify t target; target
                 | t -> t) ts
           in
           if List.for_all (fun t -> t = TInt) ts then
             TArrStatic (TInt, List.length elems)
           (* Phase Math: accept uniform float element arrays. Runtime
              representation is still int (Q16.16) per §12.1, but the
              declared element type matters for downstream fmul/fdiv
              unification. *)
           else if List.for_all (fun t -> t = TFloat) ts then
             TArrStatic (TFloat, List.length elems)
           else
             let get_inner_len t =
               match t with
               | TArrStatic (TInt, k) -> k
               | _ -> raise (Error "Array elements must all be int or all be arrays of int with matching length")
             in
             let k = get_inner_len (List.hd ts) in
             if List.for_all (fun t -> t = TArrStatic (TInt, k)) ts then
               TMat (TInt, List.length elems, k)
             else
               raise (Error "Array elements must all be int or all be arrays of int with matching length"))

  | Index1 (e, i) ->
      let t = element env e in
      unify_at env i TInt "array index must be int";
      t

  | IndexSet1 (e, i, v) ->
      let t = element env e in
      unify_at env i TInt "array index must be int";
      unify_at env v t "a.(i) <- v: value type does not match element type";
      TUnit

  | Unit -> TUnit

  | Ref e ->
      let t = infer env e in
      TRef t

  | Deref e ->
      (* No TVar arm: tvar_bindable rejects TRef, so a ref must be
         annotation- or literal-concrete — refs stay second-class. *)
      (match resolve (infer env e) with
       | TRef t -> t
       | _ -> at_expr e (fun () -> raise (Error "! requires a ref")))

  | RefSet (r, v) ->
      let tr = infer env r in
      let tv = infer env v in
      (match resolve tr with
       | TRef t ->
           unify_pair t tv "ref := value type mismatch"
             ("ref holds", "value is");
           TUnit
       | _ -> at_expr r (fun () -> raise (Error ":= requires a ref on the left")))

  | Tuple es ->
      (* D7: structural tuple. Every element must be representable as
         an objpool cell field (one scoreboard int each). *)
      let ts = List.map (infer env) es in
      List.iter check_tuple_elem ts;
      TTuple ts

  | Record fields ->
      (* D8: the owner type resolves from the first field name (one
         global field namespace). The literal must provide the EXACT
         field set — no unknowns, no duplicates, no omissions — in any
         order. *)
      (match fields with
       | [] -> raise (Error "empty record literal")
       | (f0, _) :: _ ->
           let owner =
             match Hashtbl.find_opt record_fields f0 with
             | Some (owner, _, _) -> owner
             | None ->
                 raise (Error (Printf.sprintf
                   "unknown record field %s" f0))
           in
           let t = fresh_instance owner in
           let decl =
             match t with
             | TAdt (_, args) -> record_fields_at owner args
             | _ -> assert false in
           List.iter (fun (f, e) ->
             (match List.assoc_opt f decl with
              | None ->
                  raise (Error (Printf.sprintf
                    "record type %s has no field %s" owner f))
              | Some ft ->
                  unify_at env e ft (Printf.sprintf
                    "record type %s: field %s type mismatch" owner f));
             if List.length (List.filter (fun (f', _) -> f' = f) fields)
                > 1 then
               raise (Error (Printf.sprintf
                 "record literal mentions field %s twice" f))) fields;
           List.iter (fun (f, _) ->
             if not (List.mem_assoc f fields) then
               raise (Error (Printf.sprintf
                 "record literal of type %s is missing field %s"
                 owner f))) decl;
           t)

  | Field (e, f) ->
      (* D8: r.x — the 3-cmd single-field read. *)
      (match Hashtbl.find_opt record_fields f with
       | None ->
           raise (Error (Printf.sprintf "unknown record field %s" f))
       | Some (owner, _, _) ->
           let field args = List.assoc f (record_fields_at owner args) in
           (match resolve (infer env e) with
            | TAdt (n, args) when n = owner -> field args
            | TAdt (n, _) when Hashtbl.mem record_decls n ->
                raise (Error (Printf.sprintf
                  "field %s belongs to record type %s but the value \
                   has type %s" f owner n))
            | TVar _ as tv ->
                (* Phase E: the field names its owner — pin the value. *)
                let args = List.map (fun _ -> fresh_tvar ())
                    (fst (Hashtbl.find record_decls owner)) in
                unify_msg tv (TAdt (owner, args)) (Printf.sprintf
                  ".%s requires a value of record type %s" f owner);
                field args
            | _ ->
                raise (Error (Printf.sprintf
                  ".%s requires a value of record type %s" f owner))))

  (* Phase F: lambda expression. A raw Lambda should never reach the
     REAL Phase 1 typing pass — for_lift.ml fully converts every Lambda
     into a Closure before typing ever runs (§13.12 F1 sub-decision 3)
     — so this arm exists to serve for_lift's OWN degraded-mode oracle
     call (Typing.infer on a Let RHS, used only to thread free-variable
     types for an enclosing for-loop/lambda's capture list), which
     queries the ORIGINAL pre-conversion expression. Structural and
     sound either way: params are monomorphic var binders (never
     generalized — §13.12 F1 sub-decision 1), so this is exactly the
     rule a real Lambda arm would need. *)
  | Lambda (params, body) ->
      let env' =
        List.fold_left (fun acc (p, t) -> (p, mono t) :: acc) env params in
      TFun (List.map snd params, infer env' body)

  (* Phase F: closure-conversion IR. for_lift.ml lifted this lambda's
     body into the top-level helper [fname] (already registered in
     fun_sigs by build_sigs, which runs before any def's body is
     inferred — for_lift appends synthesized helpers to the program
     BEFORE build_sigs runs) taking every capture as a leading param.
     [caps] carries exactly those captured-value expressions, so the
     split point between "captures" and "the lambda's own params" is
     simply their count. *)
  | Closure (fname, caps) ->
      if !general then begin
        if Hashtbl.mem lambda_defs fname then
          deferred := (fname, env :: !outer) :: !deferred
        else type_local env fname caps
      end;
      let (param_types, ret_type) =
        match Hashtbl.find_opt fun_schemes fname,
              Hashtbl.find_opt fun_sigs fname with
        | Some s, _ -> instantiate_fun s
        | None, Some sig_ -> sig_
        | None, None ->
            raise (Error (Printf.sprintf
              "internal error: closure-lifted helper %s has no signature — \
               this is a compiler bug" fname))
      in
      let n_caps = List.length caps in
      let (cap_types, own_types) =
        try split_at n_caps param_types
        with Error _ ->
          raise (Error (Printf.sprintf
            "internal error: closure-lifted helper %s has fewer params (%d) \
             than captured values (%d) — this is a compiler bug"
            fname (List.length param_types) n_caps))
      in
      List.iter2 (fun c ct ->
        (* The reachable mismatch is a capture whose type for_lift's
           pre-build_sigs oracle could not resolve (an App of a fun
           with omitted annotations falls back to TInt there, so the
           helper's capture param was minted as int). Ground-annotated
           producers are covered by register_ground_sigs; say how to
           fix the rest instead of claiming a compiler bug. *)
        let cap_desc =
          match c with Var n -> Printf.sprintf " '%s'" n | _ -> ""
        in
        unify_at env c ct
          (Printf.sprintf
             "lambda capture%s: the captured value's type was not \
              resolvable when the lambda was lifted (helper %s). If \
              it is produced by a function call, annotate that \
              function's parameter and return types."
             cap_desc fname))
        caps cap_types;
      type_pending fname;
      TFun (own_types, ret_type)

  | When (guard, body) ->
      unify_at env guard TBool "a `when` guard must be bool";
      infer env body

  (* Only for_lift's oracle sees one: typing proper runs after local
     functions were lifted. Monomorphic, like the lifted form. *)
  | LetFun (_, fs, e2) ->
      let env' =
        List.fold_left (fun acc (n, ps, ret, _) ->
          (n, mono (TFun (List.map snd ps, ret))) :: acc) env fs in
      List.iter (fun (_, ps, ret, body) ->
        let benv =
          List.fold_left (fun acc (p, t) -> (p, mono t) :: acc) env' ps in
        unify_msg (infer benv body) ret "local function: return type mismatch")
        fs;
      infer env' e2

  | Sugar _ | Apply _ | LetAnd _ -> raise (Error "internal error: surface syntax reached typing")

  | Nil ->
      (* E4b: 'a list — every [] mention gets a fresh element tvar,
         pinned by unification (or defaulted to TInt at the knormal
         boundary if nothing constrains it — which preserves the old
         `[]` behavior exactly). Runtime unchanged: nil is the -1
         sentinel regardless of element type. *)
      TList (fresh_tvar ())

  | Cons (h, t) ->
      let th = infer env h in
      let tt = infer env t in
      let elem = fresh_tvar () in
      unify_msg tt (TList elem) ":: tail must be a list";
      (try unify th elem
       with Unify_fail _ ->
         raise (Error (Printf.sprintf
           ":: head type %s does not match the list element type %s"
           (string_of_typ th) (string_of_typ elem))));
      TList elem

  | Region (tr, e) ->
      (* Infer the body's type and write it into the shared ref so
         knormal can read it at normalize time. §C2: v1 accepts every
         representable return type and relies on C5's per-type deep-
         copy walker to make it correct — no escape check here.
         Phase E: knormal dispatches on this ref's CONTENTS, so it gets
         the fully-zonked form (residual tvars default to TInt per
         §13.10 decision 5 — `region (fun () -> [])` walks as an int
         list, which is exactly the C5 walker's domain). *)
      let ty = infer env e in
      tr := zonk_default ty;
      ty

  | Match (scrut, arms) ->
      let tscrut = infer env scrut in
      (match resolve tscrut with
       | TAdt (name, _)
         when not (Hashtbl.mem adt_decls name)
              && not (Hashtbl.mem record_decls name) ->
           raise (Error (Printf.sprintf
             "match on a value of undeclared type %s" name))
       | _ -> ());
      (* 1. Pattern well-formedness + arm body types (binders shadow
         the outer env — assoc-list prepend). Pattern binders are
         monomorphic (they are lambda-bound, not let-bound). *)
      let arm_tys =
        List.map (fun (p, body) ->
          let binds = check_pattern tscrut p in
          List.iter (fun (n, t) -> bound n t) binds;
          infer (List.map (fun (n, t) -> (n, mono t)) binds @ env) body)
          arms
      in
      let t0 = List.hd arm_tys in
      List.iteri (fun i t ->
        unify_pair t0 t (Printf.sprintf
          "match arms must all have the same type (arm %d disagrees \
           with arm 1)" (i + 1))
          ("arm 1", Printf.sprintf "arm %d" (i + 1))) arm_tys;
      (* 2. Redundancy, 3. Exhaustiveness — Maranget usefulness checks,
         extracted above [infer]. *)
      let arms =
        List.map (fun (p, b) ->
          (p, match b with When _ -> true | _ -> false)) arms in
      check_match_redundancy tscrut arms;
      let rows =
        List.concat_map (fun (p, guarded) ->
          if guarded then [] else matrix_rows p) arms in
      check_match_exhaustive ~guards:(List.exists snd arms) tscrut rows;
      t0

  | For (i, lo, hi, body) ->
      unify_at env lo TInt "for: lo must be int";
      unify_at env hi TInt "for: hi must be int";
      let env' = (i, mono TInt) :: env in
      let _ = infer env' body in
      (* body may type as anything; for-loops are statements, result is unit *)
      TUnit

(* Type a lifted local function's body, once, when it is first used (not
   by for_lift's oracle, which undoes what it binds). *)
and type_pending f =
  match Hashtbl.find_opt pending_local f with
  | _ when not !sigs_complete -> ()
  | None -> ()
  | Some d -> Hashtbl.remove pending_local f; type_lifted f d

and type_lifted f { params; ret; body; borrowed; _ } =
  in_fun f @@ fun () ->
  List.iter (fun (n, t) -> tie_borrowed n t) params;
  let t = infer (List.map (fun (n, t) -> (n, mono t)) (borrowed @ params)) body in
  at_expr body (fun () -> at_expr (tail_expr body) (fun () ->
    try unify ret t with Unify_fail _ -> bad_result f ret t))

(* The same in the second attempt, before the call or closure [f] [args]
   itself is typed: [f] is generalized once its group is done. *)
and type_local env f args =
  match Hashtbl.find_opt pending_local f with
  | None -> ()
  | Some d ->
      Hashtbl.remove pending_local f;
      List.iteri (fun i (_, t) ->
        if i < d.n_caps then
          try unify (infer env (List.nth args i)) t with Unify_fail _ -> ())
        d.params;
      let scopes = env :: !outer in
      match List.assoc_opt d.group !active with
      | Some members ->
          members := f :: !members;
          within ~scopes ~groups:!active (fun () -> type_lifted f d)
      | None ->
          let members = ref [f] and mark = !deferred in
          within ~scopes ~groups:((d.group, members) :: !active) (fun () ->
            type_lifted f d);
          settle mark;
          List.iter (fun g -> Hashtbl.replace typed g ()) !members;
          let outside = free_outside env in
          List.iter (fun g ->
            let (ps, r) = Hashtbl.find fun_sigs g in
            Hashtbl.replace fun_schemes g (quantify ~outside (r :: ps), ps, r))
            !members

(* Type the waiting lambdas that are newer than [mark]. *)
and settle mark =
  while !deferred != mark do
    match !deferred with
    | [] -> failwith "internal error: typing lost a lambda"
    | (f, scopes) :: rest ->
        deferred := rest;
        if not (Hashtbl.mem typed f) then begin
          within ~scopes ~groups:!active (fun () ->
            type_lifted f (Hashtbl.find lambda_defs f));
          Hashtbl.replace typed f ()
        end
  done

(* Type the body of the loop that a call of [f] starts. A value it leaves
   is dropped: loops are statements. *)
and type_loop env f =
  match Hashtbl.find_opt loop_bodies f with
  | _ when not !sigs_complete -> ()
  | None -> ()
  | Some (i, body, borrowed) ->
      Hashtbl.replace typed f ();
      ignore (infer (((i, mono TInt) :: env)
                     @ List.map (fun (n, t) -> (n, mono t)) borrowed) body)

(* Hard-coded builtin signatures, dispatched from the guarded App arm
   in [infer] via [is_builtin_app] — the two must list the same
   (name, arity) pairs. *)
and infer_builtin_app env f args =
  let unify_at env e t msg =
    let te = infer env e in
    at_expr e (fun () -> unify_msg te t msg) in
  match f, args with
  | _ when Builtins.(is_format f || arity f <> None) ->
      infer_text_app env f args
  (* Phase B builtins, E4b-generic: is_nil : 'a list -> bool,
     head : 'a list -> 'a, tail : 'a list -> 'a list. The pre-E4b
     accept-anything laxity is gone — unification makes the let-binding
     pattern `let l = 1 :: [] in head(l)` type directly, which was the
     only reason for it. *)
  | "is_nil", [arg] ->
      unify_at env arg (TList (fresh_tvar ()))
        "is_nil: arg must be a list";
      TBool

  | "__not", [a] ->
      unify_at env a TBool "not: arg must be bool";
      TBool
  | _, [] ->
      (match fresh_tvar () with
       | TVar r as t -> unreached := r :: !unreached; t
       | t -> t)

  | "to_float", [a] ->
      unify_at env a TInt "to_float: arg must be int";
      TFloat
  | "to_int", [a] ->
      unify_at env a TFloat "to_int: arg must be float";
      TInt
  (* Phase N §12.1: TFloat and TInt share the same 32-bit runtime
     representation, so bit-level reinterpretation is free. These
     builtins are pure typing coercions with zero codegen cost — used
     by lib/math.mcaml to compute fractional-raw = x_bits mod 65536
     etc. on a Q16.16 value. *)
  | "raw_of_float", [a] ->
      unify_at env a TFloat "raw_of_float: arg must be float";
      TInt
  | "float_of_raw", [a] ->
      unify_at env a TInt "float_of_raw: arg must be int";
      TFloat

  | "Array.make", [n; v] ->
      unify_at env n TInt "Array.make: length must be int";
      let tv = infer env v in
      (match resolve tv with
       | TVar _ -> ()
       | t ->
           Option.iter (fun kind ->
             at_expr v (fun () -> raise (Error (Printf.sprintf
               "Array.make: an array cannot hold a %s" kind))))
             (tvar_bindable t));
      TArray tv
  | "Array.get", [a; i] -> infer env (Index1 (a, i))
  | "Array.set", [a; i; v] -> infer env (IndexSet1 (a, i, v))
  | "Array.length", [a] ->
      (match resolve (infer env a) with
       | TArrStatic _ | TMat _ -> ()
       | t -> at_expr a (fun () ->
           unify_msg t (TArray (fresh_tvar ()))
             "Array.length: argument must be an array"));
      TInt
  | "head", [arg] ->
      let elem = fresh_tvar () in
      unify_at env arg (TList elem) "head: arg must be a list";
      elem
  | "tail", [arg] ->
      let elem = fresh_tvar () in
      unify_at env arg (TList elem) "tail: arg must be a list";
      TList elem
  | _ ->
      (* unreachable: the App arm's [is_builtin_app] guard admits
         exactly the pairs above *)
      assert false

(* The functions of builtins.ml. *)
and infer_text_app env f args =
  let name = Builtins.shown f in
  let want what e t =
    let te = infer env e in
    at_expr e (fun () -> unify_msg te t (name ^ ": " ^ what)) in
  let all ts r =
    List.iteri (fun i (e, t) ->
      want (if List.length ts = 1 then "argument type mismatch"
            else Printf.sprintf "argument %d has the wrong type" (i + 1)) e t)
      (List.combine args ts);
    r in
  match Builtins.base f, args with
  | f, Str s :: args when Builtins.is_format f ->
      List.iteri (fun i (h, e) ->
        want (Printf.sprintf "argument %d is printed with %%%c" (i + 1)
                (Builtins.hole_letter h)) e (Builtins.hole_typ h))
        (List.combine Builtins.(holes (parse_format s)) args);
      if f = Builtins.print_format then TUnit else TString
  | "String.length", _ -> all [ TString ] TInt
  | "String.get", [ s; i ] ->
      let te = infer env s in
      at_expr s (fun () ->
        match resolve te with
        | TArray _ | TArrStatic _ ->
            raise (Error "this is an array: an element is written a.(i), \
                          and s.[i] is a character of a string")
        | _ -> unify_msg te TString "s.[i] requires a string");
      want "position must be int" i TInt;
      TChar
  | "String.sub", _ -> all [ TString; TInt; TInt ] TString
  | "String.make", _ -> all [ TInt; TChar ] TString
  | "String.cat", [ a; b ] ->
      let side e =
        let te = infer env e in
        at_expr e (fun () -> unify_msg te TString "`^` joins strings") in
      side a; side b;
      TString
  | "Char.code", _ -> all [ TChar ] TInt
  | "Char.chr", _ -> all [ TInt ] TChar
  | "Stdlib.compare", [ a; b ] ->
      compared env a b "compare: the two values have different types"
        ("first", "second");
      TInt
  | "Stdlib.string_of_int", _ -> all [ TInt ] TString
  | "Stdlib.string_of_bool", _ -> all [ TBool ] TString
  | "Stdlib.int_of_string_opt", _ ->
      let t = TAdt ("option", [ TInt ]) in
      (match Hashtbl.find_opt ctor_info "None", Hashtbl.find_opt ctor_info "Some" with
       | Some ("option", [], _), Some ("option", [ TParam _ ], _) -> all [ TString ] t
       | _ -> raise (Error "int_of_string_opt needs the predefined option \
                            type, which this program declares differently"))
  | ("Stdlib.print_string" | "Stdlib.print_endline"), _ -> all [ TString ] TUnit
  | "Stdlib.print_int", _ -> all [ TInt ] TUnit
  | "Stdlib.print_char", _ -> all [ TChar ] TUnit
  | ("Stdlib.print_newline" | "Stdlib.flush"), _ -> TUnit
  | f, _ -> failwith ("internal error: no type for " ^ f)

(* Two values that are compared; see [comparable]. *)
and compared env e1 e2 msg sides =
  let e1, note =
    match e1 with
    | Annot (e, TVar r) -> (e, fun t -> set_tvar r (Some t))
    | e -> (e, ignore) in
  let t1 = infer env e1 in
  let t2 = infer env e2 in
  unify_pair t1 t2 msg sides;
  note (comparable t1)

(* The element type of [e] in `e.(i)`. A matrix is only indexed twice, by
   name: `m.(i).(j)`. *)
and element env e =
  let matrix =
    match strip_loc e with
    | Index1 (m, i) ->
        (match strip_loc m with
         | Var _ ->
             (match resolve (infer env m) with
              | TMat (t, _, _) -> Some (t, i)
              | _ -> None)
         | _ -> None)
    | _ -> None in
  match matrix with
  | Some (t, i) ->
      let ti = infer env i in
      at_expr i (fun () -> unify_msg ti TInt "array index must be int");
      t
  | None ->
      match resolve (infer env e) with
      | TArrStatic (t, _) | TArray t -> t
      | TMat _ ->
          at_expr e (fun () -> raise (Error
            "a matrix element is m.(i).(j); a row on its own is not a value"))
      | t ->
          let elt = fresh_tvar () in
          at_expr e (fun () ->
            unify_msg t (TArray elt) "a.(i) requires an array");
          elt

(* Public wrapper: the historical signature. main.ml and for_lift pass
   (string * typ) list envs; schemes are internal to this module
   (§13.10 decision 2). The shadowing is deliberate — every recursive
   call above binds to the scheme-env version. *)
let infer (env : (string * typ) list) (e : expr) : typ =
  infer (List.map (fun (n, t) -> (n, mono t)) env) e

(* E4: per-def driver entry point (main.ml pass 1). Types the body
   under the param env, checks the declared return type — an
   annotation is a unification constraint, so an omitted return (a
   parser-minted TVar) just binds, while a wrong annotation is now a
   type error (§13.10 decision 6, a documented strengthening over the
   pre-E decorative return type) — then generalizes the signature into
   fun_schemes for later call sites. *)
(* [extra_env] carries bindings that are visible to the body but are
   NOT part of the signature — today the ref-typed captures a __lam
   helper borrows by slot name (For_lift.ref_captures_of, threaded in
   by main.ml). They participate in inference only; generalization
   still uses [params] alone. *)
(* for_lift's pre-typing oracle: the type [infer] gives [e] now, without
   keeping any binding it made. Its env is imprecise (match binders are
   int, calls are typed before build_sigs), so a kept binding could pin
   a parameter's tvar to a wrong type, or — when the def turns out to
   be ill-typed — make callers report follow-on errors (1d). Typing
   proper re-derives every real constraint. *)
let infer_speculative (env : (string * typ) list) (e : expr) : typ =
  let mark = !trail in
  let was = !trailing in
  trailing := true;
  let finish () = undo_to mark; trailing := was; if not was then trail := mark in
  match infer env e with
  | t -> let t = zonk_keep t in finish (); t
  | exception ex -> finish (); raise ex

let type_fun_def ?(extra_env : (string * typ) list = [])
    (name : string) (params : (string * typ) list)
    (ret : typ) (body : expr) : unit =
  let check params ret =
    List.iter (fun (n, t) -> tie_borrowed n t) params;
    let tbody = infer (extra_env @ params) body in
    (* A return-type mismatch is reported at the value returned. *)
    let at_body f =
      Srcloc.at_name name (fun () ->
        at_expr body (fun () -> at_expr (tail_expr body) f)) in
    at_body (fun () ->
      try unify ret tbody with Unify_fail _ -> bad_result name ret tbody)
  in
  (* Trail every tvar write so a failure can be rolled back (below). *)
  let mark = !trail and was = !trailing in
  trailing := true;
  let finish () = trailing := was; if not was then trail := mark in
  match in_fun name (fun () -> check params ret) with
  | () -> finish ()   (* Typing_program generalizes *)
  | exception (Error _ as e) ->
      (* The driver keeps typing later defs to report every def's first
         error (PRODUCTION_PLAN 1d), so nothing this failed inference
         did may leak into them:
         - every tvar it bound is unbound again — including tvars other
           defs share with this one (a forward or mutually recursive
           call unified a caller's param with this def's raw signature);
         - later call sites get a scheme that does not depend on it:
           fully written annotations (no type variable anywhere) are
           kept, so a caller's own mismatch against them is still
           reported, and every other position is a fresh quantified
           variable. If the body types once the annotations are
           dropped, the error was a clash with them (e.g. `n: bool`
           used as an int), so they are dropped too — otherwise every
           call site would repeat it.
         Re-raising the same exception value keeps its location. *)
      let bt = Printexc.get_raw_backtrace () in
      undo_to mark;
      let fresh_all = List.map (fun (n, _) -> (n, fresh_tvar ())) params in
      let fresh_ret = fresh_tvar () in
      (* Recursive calls must see the unannotated signature too. *)
      let saved_sig = Hashtbl.find_opt fun_sigs name in
      Hashtbl.replace fun_sigs name (List.map snd fresh_all, fresh_ret);
      let body_ok_unannotated =
        Srcloc.keep_last_exn (fun () ->
          match check fresh_all fresh_ret with
          | () -> true
          | exception Error _ -> false)
      in
      (match saved_sig with
       | Some sg -> Hashtbl.replace fun_sigs name sg
       | None -> Hashtbl.remove fun_sigs name);
      undo_to mark;
      (* for_lift's typing oracle ran over this body before typing
         proper and may already have solved its unannotated params/ret
         (e.g. `y + 1` binds y to int) — bindings older than [mark].
         Unbind each such position's whole link chain too, so callers
         sharing these tvars see them unconstrained again. *)
      let rec unlink = function
        | TVar r ->
            (match !r with
             | Some t -> set_tvar r None; unlink t
             | None -> ())
        | _ -> ()
      in
      List.iter (fun (_, t) -> unlink t) params;
      unlink ret;
      finish ();
      let rec annotated = function
        | TVar _ -> false
        | TList t | TArray t | TRef t | TArrStatic (t, _) | TMat (t, _, _) ->
            annotated t
        | TTuple ts | TAdt (_, ts) -> List.for_all annotated ts
        | TFun (ps, r) -> List.for_all annotated (r :: ps)
        | TInt | TFloat | TBool | TChar | TString | TUnit | TSelector
  | TPos | TParam _ -> true
      in
      let qs = ref [] in
      let safe t =
        if annotated t && not body_ok_unannotated then t
        else begin
          let r = ref None in
          qs := r :: !qs;
          TVar r
        end
      in
      let ps = List.map (fun (_, t) -> safe t) params in
      let r = safe ret in
      Hashtbl.replace fun_schemes name (!qs, ps, r);
      Printexc.raise_with_backtrace e bt