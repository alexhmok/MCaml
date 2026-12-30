(* partial_app.ml — function application by argument count.

   `f a1 .. ak` where [f] is a
   top-level fun of declared arity n > k desugars, post-alpha and
   pre-for_lift, into

     let __pa<N>_a1 = a1 in ... let __pa<N>_ak = ak in
     fun (__pa<N>_p{k+1}, .., __pa<N>_pn) ->
       f(__pa<N>_a1, .., __pa<N>_ak, __pa<N>_p{k+1}, .., __pa<N>_pn)

   Supplied arguments evaluate exactly once, at partial-application
   time (the let temps) — NOT per call of the resulting closure. The
   lambda then rides the entire Phase F pipeline unchanged: for_lift
   closure-converts it, closure_spec specializes call sites inlining
   exposes, and everything else takes F5's apply-dispatch runtime.
   A call with all its arguments is left alone, so it costs nothing extra.

   Deliberately NOT desugared (the ordinary arity error stays):
   - targets with an `arr[..]` / `mat[..]` parameter, which asks for a copy
     of the function specialized to the array of each call;
   - constructors, builtins, and locals whose number of parameters
     neither a definition nor an annotation gives.

   This pass also removes [Apply], the juxtaposed call `f a b`. Its
   arguments go to [f] as one call when they are no more than [f] takes;
   the rest are passed to the function that call returns, so
   `let add x = fun y -> x + y` can be called `add 1 2`. The name of a
   top-level function used as a value (`map inc xs`) becomes a lambda
   calling it.

   Runs after alpha (binder names are globally unique; a local
   shadowing a fun name was already renamed, so an App callee that
   matches a top-level fun name really is that fun) and before
   for_lift (which consumes the synthesized Lambda). Minted binder
   names use the "__pa" prefix + a global counter, which alpha can
   never produce, preserving global uniqueness. *)

open Ast

let counter = ref 0

let first_class_param (t : typ) : bool =
  match t with
  | TArrStatic _ | TMat _ -> false
  | _ -> true

(* arity map: top-level fun name -> declared param types *)
let build_map (program : def list) : (string, typ list) Hashtbl.t =
  let m = Hashtbl.create 16 in
  List.iter (function
    | Fun (name, params, _, _) ->
        Hashtbl.replace m name (List.map snd params)
    | _ -> ()) program;
  m

(* How many arguments each call in a chain takes, for a function that
   returns a function that ..: [1; 1] for `let add x = fun y -> x + y`
   or for a parameter of type `int -> (int -> int)`. *)
let rec typ_groups (t : typ) : int list =
  match t with
  | TFun (ps, r) -> List.length ps :: typ_groups r
  | TVar { contents = Some t } -> typ_groups t
  | _ -> []

(* [groups] of each name bound to a function so far. Names are unique
   after alpha, so one table serves every scope. *)
let groups : (string, int list) Hashtbl.t = Hashtbl.create 16

let rec value_groups (e : expr) : int list =
  match e with
  | Lambda (ps, b) -> List.length ps :: value_groups b
  | Annot (e, t) -> (match typ_groups t with [] -> value_groups e | g -> g)
  | Loc (_, e) | Let (_, _, e) | Seq (_, e) | LetFun (_, _, e) -> value_groups e
  | Var x -> Option.value (Hashtbl.find_opt groups x) ~default:[]
  | App (f, args) ->
      (match Hashtbl.find_opt groups f with
       | Some (n :: gs) when n = List.length args -> gs
       | _ -> [])
  | If (_, a, b) -> (match value_groups a with [] -> value_groups b | g -> g)
  | _ -> []

let fun_groups ps ret body =
  List.length ps
  :: (match typ_groups ret with [] -> value_groups body | g -> g)

(* Parameter types of the program's own top-level functions. *)
let toplevel : (string, typ list) Hashtbl.t = Hashtbl.create 16

let note_params ps =
  List.iter (fun (p, t) ->
    match typ_groups t with [] -> () | g -> Hashtbl.replace groups p g) ps

(* `let t = head in t(args)`: call a function that is not a name. *)
let bind_head head =
  incr counter;
  let t = Printf.sprintf "__ap%d" !counter in
  let shown =
    match strip_loc head with
    | App (f, _) ->
        let f = if Hashtbl.mem toplevel f then f else Srcloc.user_var f in
        "(" ^ f ^ " ...)"
    | _ -> "(...)" in
  Hashtbl.replace Typing_core.shown_as t shown;
  t

let rec take n = function
  | x :: xs when n > 0 -> let (a, b) = take (n - 1) xs in (x :: a, b)
  | xs -> ([], xs)

(* Call [f], then what it returns, with as many of [args] as each takes.
   Where the chain is unknown, everything left goes in one call. *)
let rec call_chain f gs args =
  match gs, args with
  | 0 :: gs, Unit :: rest -> call_rest (App (f, [])) gs rest
  | n :: gs, _ when List.length args > n ->
      let first, rest = take n args in
      call_rest (App (f, first)) gs rest
  | _ -> App (f, args)

and call_rest call gs rest =
  if rest = [] then call
  else
    let t = bind_head call in
    if gs <> [] then Hashtbl.replace groups t gs;
    Let (t, call, call_chain t gs rest)

(* Arguments are evaluated before the first call of a chain, so each one
   that could do something is bound first. *)
let with_args args k =
  let rec atom e =
    match strip_loc e with
    | Int _ | Float _ | Bool _ | Var _ | Unit | Nil | Lambda _ -> true
    | Annot (e, _) -> atom e
    | _ -> false in
  let binds, args =
    List.fold_right (fun a (bs, args) ->
      if atom a then (bs, a :: args)
      else begin
        incr counter;
        let t = Printf.sprintf "__arg%d" !counter in
        ((t, a) :: bs, Var t :: args)
      end) args ([], []) in
  List.fold_right (fun (t, a) e -> Let (t, a, e)) binds (k args)

(* The expression being rewritten, so that an error in the call a partial
   application makes later points at the application. *)
let here : Srcloc.t option ref = ref None

let located e = match !here with Some l -> Loc (l, e) | None -> e

(* `not` is an ordinary name, as in OCaml: unless the program defines it,
   a call is the builtin `__not`, and the name alone a function. *)
let is_not f = f = "not" && not (Hashtbl.mem toplevel f)

(* Every top-level name the program defines. *)
let own : (string, unit) Hashtbl.t = Hashtbl.create 16

(* The full name of a function in builtins.ml and its number of arguments. *)
let builtin f =
  let g =
    if Builtins.is_dotted f then Some f
    else if Hashtbl.mem own f then None
    else Builtins.full f in
  Option.bind g (fun g ->
    Option.map (fun n -> (Srcloc.rename_use ~src:f g, n)) (Builtins.arity g))

(* A comparison works on values of several types and compiles to different
   code for strings, so typing notes the type of the operands in an
   annotation around the first (Typing_infer.comparable); erase.ml reads it. *)
let compared a = Annot (a, TVar (ref None))

let is_comparison = function
  | Eq | Neq | Lt | Leq | Gt | Geq -> true
  | _ -> false

let builtin_call g args =
  match Builtins.base g, args with
  | "Stdlib.compare", a :: rest -> App (g, compared a :: rest)
  | _ -> App (g, args)
(* So are `incr` and `decr`. Written out, so that `incr r` changes a ref
   in place. *)
let is_step f = (f = "incr" || f = "decr") && not (Hashtbl.mem toplevel f)

let step f r =
  RefSet (Var r, BinOp ((if f = "incr" then Add else Sub), Deref (Var r), Int 1))

let rec rw (m : (string, typ list) Hashtbl.t) (e : expr) : expr =
  match e with
  | (Var f | App (f, _)) when builtin f <> None -> rw_builtin m f e
  | Apply (Var f, args) when builtin f <> None -> rw m (App (f, args))
  | App (f, [ a ]) when is_not f -> App (Srcloc.rename_use ~src:f "__not", [ rw m a ])
  | Var f when is_not f ->
      Lambda ([ ("__b", TBool) ], App (Srcloc.rename_use ~src:f "__not", [ Var "__b" ]))
  | App (f, [ a ]) when is_step f ->
      let a = rw m a in
      (match strip_loc a with
       | Var r -> step f r
       | _ ->
           incr counter;
           let r = Printf.sprintf "__arg%d" !counter in
           Let (r, a, step f r))
  | Var f when is_step f -> Lambda ([ ("__r", TRef TInt) ], step f "__r")
  | Apply (h, args) ->
      (match strip_loc h, args with
       | Var f, [ a ] ->
           (match strip_loc a, Hashtbl.find_opt m f with
            | Tuple es, Some ((TInt | TFloat | TBool) :: _ :: _ as ps)
              when List.length es = List.length ps ->
                raise (Typing_core.Error (Printf.sprintf
                  "%s takes %d arguments, written `%s a b`; `(a, b)` is one \
                   tuple" f (List.length ps) f))
            | _ -> ())
       | _ -> ());
      (match strip_loc h with
       | Var f ->
           (match Hashtbl.find_opt groups f with
            | Some (n :: _ as gs) when List.length args > n ->
                with_args (List.map (rw m) args) (call_chain f gs)
            (* Not known to take a unit: `k ()` passes nothing. *)
            | None | Some [] when List.map strip_loc args = [ Unit ] ->
                App (f, [])
            | _ -> rw m (App (f, args)))
       | _ ->
           let h = rw m h in
           let t = bind_head h in
           Let (t, h, with_args (List.map (rw m) args)
                        (call_chain t (value_groups h))))
  (* for_lift.ml handles the name of a local function. *)
  | Var f when (match Hashtbl.find_opt toplevel f with
                | Some ps -> List.for_all first_class_param ps
                | None -> false) ->
      if Hashtbl.find m f = [] then Lambda ([], App (f, []))
      else rw m (App (f, []))
  | App (f, args) ->
      let args = List.map (rw m) args in
      (match Hashtbl.find_opt m f with
       | Some ptypes
         when List.length args < List.length ptypes
              && List.for_all first_class_param ptypes ->
           incr counter;
           let n = !counter in
           let k = List.length args in
           let temp i = Printf.sprintf "__pa%d_a%d" n (i + 1) in
           let pname i = Printf.sprintf "__pa%d_p%d" n (i + 1) in
           let temps = List.mapi (fun i _ -> temp i) args in
           let left = List.filteri (fun i _ -> i >= k) ptypes in
           (* `f 3` for `let f x () = ..` is called as `g ()`, which
              passes nothing. *)
           let only_unit = (left = [TUnit]) in
           let rest =
             if only_unit then [] else List.mapi (fun i _ -> pname (k + i)) left
           in
           (* fresh unification vars for the lambda binders — the App
              in the body pins them against f's signature; sharing the
              decl's own TVar refs across defs is what we're avoiding *)
           let lam_params = List.map (fun p -> (p, TVar (ref None))) rest in
           let call =
             App (f, List.map (fun v -> Var v) temps
                     @ if only_unit then [Unit]
                       else List.map (fun p -> Var p) rest)
           in
           List.fold_right2 (fun t a acc -> Let (t, a, acc))
             temps args (Lambda (lam_params, located call))
       | Some _ -> App (f, args)
       | None ->
           (* A local function value given some of its arguments. *)
           (match Hashtbl.find_opt groups f with
            | Some (n :: _) when args <> [] && List.length args < n ->
                incr counter;
                let id = !counter in
                let name k i = Printf.sprintf "__pa%d_%s%d" id k (i + 1) in
                let temps = List.mapi (fun i _ -> name "a" i) args in
                let rest =
                  List.init (n - List.length args)
                    (fun i -> name "p" (i + List.length args)) in
                List.fold_right2 (fun t a acc -> Let (t, a, acc)) temps args
                  (Lambda (List.map (fun p -> (p, TVar (ref None))) rest,
                           located (App (f, List.map (fun v -> Var v)
                                              (temps @ rest)))))
            | _ -> App (f, args)))
  | Int _ | Float _ | Bool _ | Char _ | Str _ | Var _ | Selector _ | Coord _
  | Command _ | Unit | Nil -> e
  | BinOp (op, a, b) when is_comparison op ->
      let a = rw m a in BinOp (op, compared a, rw m b)
  | BinOp (op, a, b) -> BinOp (op, rw m a, rw m b)
  | Let (x, a, b) ->
      let a = rw m a in
      (match value_groups a with
       | [] -> () | g -> Hashtbl.replace groups x g);
      Let (x, a, rw m b)
  | If (c, a, b) -> If (rw m c, rw m a, rw m b)
  | Seq (a, b) -> Seq (rw m a, rw m b)
  | Array es -> Array (List.map (rw m) es)
  | Index1 (a, i) -> Index1 (rw m a, rw m i)
  | IndexSet1 (a, i, v) -> IndexSet1 (rw m a, rw m i, rw m v)
  | FieldSet (a, f, v) -> FieldSet (rw m a, f, rw m v)
  | Ref a -> Ref (rw m a)
  | Deref a -> Deref (rw m a)
  | RefSet (r, v) -> RefSet (rw m r, rw m v)
  | For (i, lo, hi, body) -> For (i, rw m lo, rw m hi, rw m body)
  | Cons (h, t) -> Cons (rw m h, rw m t)
  | Region (tr, a) -> Region (tr, rw m a)
  | Match (s, arms) ->
      Match (rw m s, List.map (fun (p, b) -> (p, rw m b)) arms)
  | Tuple es -> Tuple (List.map (rw m) es)
  | Record fields -> Record (List.map (fun (f, v) -> (f, rw m v)) fields)
  | Field (a, f) -> Field (rw m a, f)
  | Lambda (params, body) -> note_params params; Lambda (params, rw m body)
  | Closure (f, caps) -> Closure (f, List.map (rw m) caps)
  | When (g, b) -> When (rw m g, rw m b)
  | Annot (a, t) -> Annot (rw m a, t)
  | LetAnd _ -> failwith "internal error: `let .. and ..` after alpha"
  | LetFun (rc, fs, b) ->
      (* Alpha made the names unique, so one table does for all scopes. *)
      List.iter (fun (n, ps, t, b) ->
        note_params ps;
        Hashtbl.replace groups n (fun_groups ps t b);
        Hashtbl.replace m n (List.map snd ps)) fs;
      LetFun (rc, List.map (fun (n, ps, t, b) -> (n, ps, t, rw m b)) fs, rw m b)
  | Sugar _ -> e
  | Loc (l, a) ->
      let outer = !here in
      here := Some l;
      let a = Srcloc.with_loc l (fun () -> rw m a) in
      here := outer;
      Loc (l, a)

(* The name of a builtin function, or a call of it. *)
and rw_builtin m f e =
  let g, n = Option.get (builtin f) in
  let args = match e with App (_, args) -> List.map (rw m) args | _ -> [] in
  match g, List.map strip_loc args, e with
  | "Stdlib.flush", [ Var "stdout" ], _ -> App (g, [])
  | "Stdlib.flush", _, _ ->
      raise (Typing_core.Error "flush is only used as `flush stdout`")
  | _, [ Unit ], _ when n = 0 -> App (g, [])
  | _, [], Var _ when n = 0 -> Lambda ([], App (g, []))
  | _ ->
      let given = List.length args in
      if given >= n then builtin_call g args
      else begin
        incr counter;
        let id = !counter in
        let name k i = Printf.sprintf "__pa%d_%s%d" id k (i + 1) in
        let temps = List.mapi (fun i _ -> name "a" i) args in
        let rest = List.init (n - given) (fun i -> name "p" (i + given)) in
        List.fold_right2 (fun t a e -> Let (t, a, e)) temps args
          (Lambda (List.map (fun p -> (p, TVar (ref None))) rest,
                   located (builtin_call g
                              (List.map (fun v -> Var v) (temps @ rest)))))
      end

let run (program : def list) : def list =
  Hashtbl.reset own;
  List.iter (function
    | Fun (n, _, _, _) | Val (n, _) -> Hashtbl.replace own n ()
    | _ -> ()) program;
  here := None;
  let m = build_map program in
  Hashtbl.reset groups;
  Hashtbl.reset toplevel;
  Hashtbl.iter (Hashtbl.replace toplevel) m;
  List.iter (function
    | Fun (n, ps, t, b) ->
        note_params ps;
        Hashtbl.replace groups n (fun_groups ps t b)
    | _ -> ()) program;
  List.map (function
    | Fun (name, params, ret, body) -> Fun (name, params, ret, rw m body)
    | d -> d) program
  |> Short_circuit.run

(* Restart temp numbering (language server re-analysis). *)
let reset () = counter := 0
