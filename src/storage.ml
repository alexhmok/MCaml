(* storage.ml — where each ref and array literal lives.

   To the programmer there is one kind of ref and one kind of array. Each
   `ref e` and `[| .. |]` gets one of two representations here:

     fixed   a place chosen at compile time: the score `$ref_<name>`, or
             `mcaml:heap arr<N>`. Every run of the expression uses the same
             place. Cheap, and still readable after the run.
     heap    a new cell each time, named by an index like any heap value.

   Fixed is chosen only for `let x = ref e in ..` / `let x = [| .. |] in ..`,
   and only if the program cannot tell it from a new cell. When in doubt the
   answer is heap.

   Why a fixed x is safe. "Use" below means reading or writing x, by any
   code. The program could tell the two apart only by using the cell of one
   run of the binding after another run of the same binding has started: that
   run overwrites the place. Let F be the function that holds the binding
   (loops and lambdas are functions of their own by now, so F has no loop
   and one activation of F runs the binding at most once).

   1. x is only ever used directly: `!x`, `x := e`, `x.(i)`, `x.(i) <- e`,
      `Array.length x`; handed to a lifted loop or local function that is
      called there and then, or (arrays) to an `arr[..]` parameter that is
      itself only used in these ways; or (refs) captured by a closure. So
      the code that can use the cell of one activation A of F is: A itself,
      what A calls with x, and the closures that captured x ("carriers":
      directly, or by capturing another carrier).
   2. No carrier is ever stored in data, a ref or an array, or returned by
      F. A carrier made in A is therefore only in variables of A and of
      what A calls. After A has ended nobody can use its cell.
   3. So another run of the binding matters only while A is active: F must
      be entered again by a call that A makes, at any depth. A call that may
      enter F again is accepted only if x is not used later in A (nor any
      variable that may hold a carrier), and neither x nor a carrier is
      handed to it. Then nothing uses A's cell from that call on.

   "May enter again" follows direct calls, calls of function values and
   `function mcaml:f` in a `cmd!`. For function values the module computes
   which closures each variable, parameter and result may hold ([flow],
   [result]); everything read back from data, refs and arrays may be any
   closure that was ever put into one ([stored]). All of these only grow
   until nothing changes, over the whole program and without regard to
   order or context, so they include whatever can happen.

   Two more reasons to accept x. If nothing in the program calls F, then F
   runs once in a run of the program, and so does the binding; what an
   earlier run left is gone, since closures and data are cells of a heap
   that is emptied between runs. And if x is an array whose elements are
   constants and which nothing writes to, every cell would look the same.

   Array parameters follow their arguments. If any argument is on the heap,
   the parameter becomes an ordinary array, and so does every other
   argument given to it.

   Runs on the typed program with annotations erased (Erase), between
   for_lift, which passes refs and arrays to its helpers under their own
   names, and knormal, which asks [on_heap]. A fixed ref is found by its
   name, so the parameters that carry it are removed again. *)

open Ast
module S = Set.Make (String)

type kind =
  | Cell                                  (* ref *)
  | Row of int                            (* array literal of n elements *)
  | Grid of int * int                     (* matrix literal *)

type site = {
  owner : string;
  kind : kind;
  constant : bool;                        (* array of constants *)
  loc : Srcloc.t option;
}

(* name -> why it is on the heap *)
let heap : (string, string) Hashtbl.t = Hashtbl.create 16

let on_heap (x : string) : bool = Hashtbl.mem heap x

(* MCAML_NO_FIXED_REFS=1: everything on the heap, to compare the two. Not
   part of MCAML_O0: programs may read `$ref_<name>` after a run. *)
let no_fixed = Sys.getenv_opt "MCAML_NO_FIXED_REFS" = Some "1"

(* Top-level arrays on the heap, in source order. Each has a permanent cell
   with this index (see main.ml). *)
let globals_on_heap : string list ref = ref []

let permanent (x : string) : int option =
  let rec at i = function
    | [] -> None
    | y :: ys -> if x = y then Some i else at (i + 1) ys in
  at 0 !globals_on_heap

let reset () = Hashtbl.reset heap; globals_on_heap := []

let kind_of (elems : expr list) : kind =
  match matrix_rows elems with
  | Some (r :: _ as rows) -> Grid (List.length rows, List.length r)
  | _ -> Row (List.length elems)

let rec constant e =
  match strip_loc e with
  | Int _ | Float _ | Bool _ | Char _ | Str _ | Unit | Nil -> true
  | Array es -> List.for_all constant es
  | _ -> false

let is_static t =
  match Typing_unify.resolve t with
  | TArrStatic _ | TMat _ -> true
  | _ -> false

(* ---- the program ---- *)

type prog = {
  funs : (string, (string * typ) list * expr) Hashtbl.t;
  order : string list;
  sites : (string, site) Hashtbl.t;
}

let collect (program : program) : prog =
  let funs = Hashtbl.create 32 and sites = Hashtbl.create 32 in
  let order =
    List.filter_map (function
      | Fun (f, ps, _, b) -> Hashtbl.replace funs f (ps, b); Some f
      | _ -> None) program in
  let rec go owner e =
    (match e with
     | Let (x, e1, _) ->
         let loc = match e1 with Loc (l, _) -> Some l | _ -> None in
         (match strip_loc e1 with
          | Ref _ ->
              Hashtbl.replace sites x
                { owner; kind = Cell; constant = false; loc }
          | Array es ->
              Hashtbl.replace sites x
                { owner; kind = kind_of es; constant = List.for_all constant es;
                  loc }
          | _ -> ())
     | _ -> ());
    List.iter (go owner) (sub_exprs e) in
  List.iter (fun f -> go f (snd (Hashtbl.find funs f))) order;
  { funs; order; sites }

(* ---- condition 1: only direct uses ---- *)

(* [note x why] for every tracked name used as a value; [link a f q] for an
   array handed to the array parameter q of f; [written a] for an element store. *)
let direct_uses p ~(globals : string list) ~note ~link ~written =
  let params : (string, kind) Hashtbl.t = Hashtbl.create 16 in
  Hashtbl.iter (fun _ (ps, _) ->
    List.iter (fun (x, t) ->
      match Typing_unify.resolve t with
      | TArrStatic (_, n) -> Hashtbl.replace params x (Row n)
      | TMat (_, m, n) -> Hashtbl.replace params x (Grid (m, n))
      | _ -> ()) ps) p.funs;
  let kind x =
    match Hashtbl.find_opt p.sites x with
    | Some s -> Some s.kind
    | None ->
        if List.mem x globals then Some (Row 0) else Hashtbl.find_opt params x in
  let array x = match kind x with Some (Row _) -> true | _ -> false in
  let grid x = match kind x with Some (Grid _) -> true | _ -> false in
  let value why e =
    match strip_loc e with
    | Var x when kind x <> None -> note x why
    | _ -> () in
  (* Array elements read or written in place: the array's name and the
     index expressions. *)
  let element a i =
    match strip_loc a with
    | Var x when array x -> Some (x, [ i ])
    | Index1 (m, j) ->
        (match strip_loc m with
         | Var x when grid x -> Some (x, [ j; i ])
         | _ -> None)
    | _ -> None in
  let rec go why e =
    let r = go "it is used as a value" in
    match e with
    | Loc (_, e) -> go why e
    | Var _ -> value why e
    | Deref a when (match strip_loc a with Var _ -> true | _ -> false) -> ()
    | RefSet (a, v) when (match strip_loc a with Var _ -> true | _ -> false) ->
        go "it is stored in a ref" v
    | App ("Array.get", [ a; i ]) -> go why (Index1 (a, i))
    | App ("Array.set", [ a; i; v ]) -> go why (IndexSet1 (a, i, v))
    | Index1 (a, i) ->
        (match element a i with
         | Some (_, is) -> List.iter r is
         | None ->
             (match strip_loc a with
              | Var x when grid x -> note x "a row of it is used as a value"; r i
              | _ -> r a; r i))
    | IndexSet1 (a, i, v) ->
        (match element a i with
         | Some (x, is) -> written x; List.iter r is
         | None ->
             (match strip_loc a with
              | Var x when grid x -> note x "a row of it is replaced"; r i
              | _ -> r a; r i));
        go "it is stored in an array" v
    | App ("Array.length", [ a ]) ->
        (match strip_loc a with
         | Var x when array x || grid x -> ()
         | Index1 (m, i)
           when (match strip_loc m with Var x -> grid x | _ -> false) -> r i
         | _ -> r a)
    | App (f, args) ->
        (match Hashtbl.find_opt p.funs f with
         | Some (ps, _) when List.compare_lengths ps args = 0 ->
             List.iter2 (fun (q, t) a ->
               match strip_loc a with
               | Var x when x = q -> ()            (* a lifted capture *)
               | Var x when is_static t && (array x || grid x) -> link x f q
               | _ ->
                   go (Printf.sprintf "it is passed to '%s'"
                         (Typing_core.shown (Srcloc.user_fun f))) a) ps args
         | _ -> List.iter (go "it is passed to a function") args)
    | Closure (f, caps) ->
        let ps = match Hashtbl.find_opt p.funs f with
          | Some (ps, _) -> ps | None -> [] in
        let n = List.length caps in
        List.iteri (fun i (q, t) ->
          if i >= n && is_static t then
            note q "it belongs to a function used as a value") ps;
        List.iteri (fun i c ->
          match strip_loc c, List.nth_opt ps i with
          | Var x, Some (q, _) when x = q && kind x = Some Cell -> ()
          | _ -> go "it is captured by a function used as a value" c) caps
    | Tuple _ | Record _ | Cons _ ->
        List.iter (go "it is stored in data") (sub_exprs e)
    | Array es -> List.iter (go "it is stored in an array") es
    | Ref a -> go "it is stored in a ref" a
    | FieldSet (a, _, v) -> r a; go "it is stored in data" v
    | Let (_, a, b) ->
        (match strip_loc a with
         | Ref a -> go "it is stored in a ref" a
         | Array es ->
             List.iter (fun e -> match strip_loc e with
               | Array row -> List.iter (go "it is stored in an array") row
               | _ -> go "it is stored in an array" e) es
         | _ -> go "it is given another name" a);
        go why b
    | Seq (a, b) -> r a; go why b
    | If (c, a, b) -> r c; go why a; go why b
    | Match (s, arms) -> r s; List.iter (fun (_, b) -> go why b) arms
    | e -> List.iter r (sub_exprs e) in
  Hashtbl.iter (fun _ (_, b) -> go "it is returned" b) p.funs

(* ---- which closures a name may hold ---- *)

type flow = {
  var : (string, S.t) Hashtbl.t;          (* variables and parameters *)
  result : (string, S.t) Hashtbl.t;       (* of a function *)
  mutable stored : S.t;                   (* put into data, a ref, an array *)
  mutable makes : (string * expr list) list;   (* every Closure *)
}

let get tbl x = Option.value (Hashtbl.find_opt tbl x) ~default:S.empty

(* The closures [e] may evaluate to, once the tables are complete. Calls
   [def x s] / [res f s] / [store s] for what it passes on. *)
let rec value p fl ~def ~store e : S.t =
  let r = value p fl ~def ~store in
  let keep e = store (r e) in
  let bind f args =
    match Hashtbl.find_opt p.funs f with
    | None -> ()
    | Some (ps, _) ->
        (* A unit argument may be missing or extra; it holds nothing. *)
        let rec go ps args =
          match ps, args with
          | (x, _) :: ps, a :: args -> def x a; go ps args
          | _ -> () in
        go ps args in
  match e with
  | Var x -> get fl.var x
  | Loc (_, e) | Annot (e, _) | Region (_, e) -> r e
  | Let (x, a, b) -> def x (r a); r b
  | Seq (a, b) | When (a, b) -> ignore (r a); r b
  | If (c, a, b) -> ignore (r c); let a = r a in S.union a (r b)
  | Match (s, arms) ->
      let s = S.union (r s) fl.stored in
      List.fold_left (fun acc (pat, b) ->
        List.iter (fun x -> def x s) (pattern_binders pat);
        S.union acc (r b)) S.empty arms
  | Closure (f, caps) ->
      bind f (List.map r caps);
      S.singleton f
  | App (f, args) when Hashtbl.mem p.funs f ->
      bind f (List.map r args);
      get fl.result f
  | App ("Array.length", [ a ]) -> ignore (r a); S.empty
  | App (f, args) ->
      let args = List.map r args in
      let targets = get fl.var f in
      if S.is_empty targets then begin
        (* A builtin or a constructor. *)
        List.iter store args;
        if Typing_core.is_constructor f then S.empty else fl.stored
      end
      else
        S.fold (fun g acc ->
          let caps =
            List.fold_left (fun n (h, caps) ->
              if h = g then List.length caps else n) 0 fl.makes in
          bind g (List.init caps (fun _ -> S.empty) @ args);
          S.union acc (get fl.result g)) targets S.empty
  | Deref a | Field (a, _) -> ignore (r a); fl.stored
  | Index1 (a, i) -> ignore (r a); ignore (r i); fl.stored
  | IndexSet1 (a, i, v) -> ignore (r a); ignore (r i); keep v; S.empty
  | RefSet (a, v) | FieldSet (a, _, v) -> ignore (r a); keep v; S.empty
  | Ref _ | Tuple _ | Record _ | Cons _
  | Array _ -> List.iter keep (sub_exprs e); S.empty
  | e -> List.iter (fun e -> ignore (r e)) (sub_exprs e); S.empty

(* [tables]: arrays that are followed like closures. *)
let flows ?(tables = []) (p : prog) : flow =
  let fl = { var = Hashtbl.create 64; result = Hashtbl.create 32;
             stored = S.empty; makes = [] } in
  let rec closures e =
    (match e with
     | Closure (f, caps) -> fl.makes <- (f, caps) :: fl.makes
     | _ -> ());
    List.iter closures (sub_exprs e) in
  Hashtbl.iter (fun _ (_, b) -> closures b) p.funs;
  List.iter (fun g -> Hashtbl.replace fl.var g (S.singleton g)) tables;
  if fl.makes <> [] || tables <> [] then begin
    let changed = ref true in
    let grow tbl x s =
      let old = get tbl x in
      if not (S.subset s old) then begin
        Hashtbl.replace tbl x (S.union old s); changed := true
      end in
    let store s =
      if not (S.subset s fl.stored) then begin
        fl.stored <- S.union fl.stored s; changed := true
      end in
    while !changed do
      changed := false;
      List.iter (fun f ->
        let (_, b) = Hashtbl.find p.funs f in
        grow fl.result f (value p fl ~def:(grow fl.var) ~store b)) p.order
    done
  end;
  fl

let value_of p fl e = value p fl ~def:(fun _ _ -> ()) ~store:ignore e

(* ---- what a call may enter ---- *)

type target = Known of string | Anything

let targets p fl e : target list =
  match e with
  | App (f, _) when Hashtbl.mem p.funs f -> [ Known f ]
  | App (f, _) -> List.map (fun g -> Known g) (S.elements (get fl.var f))
  | Command c ->
      List.filter_map (function
        | Some g when Assertion.is_file g -> None    (* never comes back *)
        | Some g when Hashtbl.mem p.funs g -> Some (Known g)
        | _ -> Some Anything) (Call_windows.command_calls c)
  | _ -> []

(* [enters f t]: a call of [t] may run [f], at any depth. *)
let enters p fl : string -> target -> bool =
  let next = Hashtbl.create 32 in
  Hashtbl.iter (fun f (_, b) ->
    let rec go acc e = List.fold_left go (targets p fl e @ acc) (sub_exprs e) in
    Hashtbl.replace next f (List.sort_uniq compare (go [] b))) p.funs;
  let reach = Hashtbl.create 32 in
  let from f =
    match Hashtbl.find_opt reach f with
    | Some s -> s
    | None ->
        let seen = Hashtbl.create 16 in
        let rec visit t =
          if not (Hashtbl.mem seen t) then begin
            Hashtbl.add seen t ();
            match t with
            | Anything -> ()
            | Known g -> List.iter visit (Hashtbl.find next g)
          end in
        visit (Known f);
        Hashtbl.replace reach f seen;
        seen in
  fun f -> function
    | Anything -> true
    | Known g -> let s = from g in Hashtbl.mem s (Known f) || Hashtbl.mem s Anything

(* ---- conditions 2 and 3 ---- *)

(* The closures that can use the cell of [x]. *)
let carriers p fl (x : string) : S.t =
  let rec grow set =
    let bigger =
      List.fold_left (fun set (f, caps) ->
        if S.mem f set then set
        else if List.exists (fun c ->
          strip_loc c = Var x
          || not (S.disjoint (value_of p fl c) set)) caps
        then S.add f set
        else set) set fl.makes in
    if S.equal bigger set then set else grow bigger in
  grow S.empty

(* Can anything in the program call [f]? *)
let called p fl : string -> bool =
  let calls = Hashtbl.create 32 in
  let rec go e =
    List.iter (fun t -> Hashtbl.replace calls t ()) (targets p fl e);
    (match e with
     | Closure (f, _) -> Hashtbl.replace calls (Known f) ()
     | _ -> ());
    List.iter go (sub_exprs e) in
  Hashtbl.iter (fun _ (_, b) -> go b) p.funs;
  fun f -> Hashtbl.mem calls (Known f) || Hashtbl.mem calls Anything

(* Can a closure that uses this ref or array outlive the run of the
   function that made it? For region_check.ml, before zonking. *)
let outlived (program : program) : string -> bool =
  let p = collect program in
  let fl = flows p in
  fun x ->
    match Hashtbl.find_opt p.sites x with
    | None -> true
    | Some s ->
        let carry = carriers p fl x in
        not (S.disjoint carry fl.stored
             && S.disjoint carry (get fl.result s.owner))

exception Shared of string

(* Walk the body of the binding's function from its end to its start.
   [after]: x may be used after the expression at hand. *)
let check_reentry p fl enters (x : string) (s : site) : unit =
  let carry = carriers p fl x in
  if not (S.disjoint carry fl.stored) then
    raise (Shared "a closure that uses it is stored");
  if not (S.disjoint carry (get fl.result s.owner)) then
    raise (Shared "a closure that uses it is returned");
  let holds v = v = x || not (S.disjoint (get fl.var v) carry) in
  let call e ~given ~after =
    if (given || after) && List.exists (enters s.owner) (targets p fl e) then
      raise (Shared (Printf.sprintf
        "'%s' may be entered again while it is in use"
        (Typing_core.shown (Srcloc.user_fun s.owner)))) in
  let rec mentions e =
    match e with
    | Var v -> holds v
    | App (f, es) -> holds f || List.exists mentions es
    | e -> List.exists mentions (sub_exprs e) in
  let rec scan after e : bool =
    match e with
    | Var v -> after || holds v
    | Let (y, a, b) ->
        let after = scan after b in
        (* Before the binding there is no cell yet. *)
        scan (after && y <> x) a
    | If (c, a, b) ->
        let a = scan after a and b = scan after b in
        scan (a || b) c
    | Match (e, arms) ->
        (* After a failed guard the arms below run. *)
        let guarded =
          List.exists (function (_, When _) -> true | _ -> false) arms in
        let after =
          after || (guarded && List.exists (fun (_, b) -> mentions b) arms) in
        let used = List.map (fun (_, b) -> scan after b) arms in
        scan (List.mem true used) e
    | App (f, args) ->
        let given =
          holds f
          || List.exists (fun a ->
               strip_loc a = Var x
               || not (S.disjoint (value_of p fl a) carry)) args in
        call e ~given ~after;
        List.fold_right (fun a after -> scan after a) args (after || given)
    | Command _ -> call e ~given:false ~after; after
    (* x itself is read or written after the other operands. *)
    | RefSet (a, v) -> scan (after || mentions a) v || mentions a
    | IndexSet1 (a, i, v) ->
        let after = after || mentions a in scan (scan after v) i
    | Index1 (a, i) -> scan (after || mentions a) i
    | e -> List.fold_right (fun e after -> scan after e) (sub_exprs e) after in
  ignore (scan false (snd (Hashtbl.find p.funs s.owner)))

(* ---- the decision ---- *)

let decide (p : prog) : unit =
  let globals = Hashtbl.fold (fun g _ l -> g :: l) Typing_core.global_vals [] in
  let note x why = if not (on_heap x) then Hashtbl.replace heap x why in
  if no_fixed then begin
    Hashtbl.iter (fun x _ -> note x "MCAML_NO_FIXED_REFS") p.sites;
    List.iter (fun g -> note g "MCAML_NO_FIXED_REFS") globals
  end;
  let links = ref [] and written = ref S.empty in
  direct_uses p ~globals ~note
    ~link:(fun a f q -> links := (a, f, q) :: !links)
    ~written:(fun a -> written := S.add a !written);
  let rec until_stable step = if step () then until_stable step in
  until_stable (fun () ->
    List.fold_left (fun again (a, _, q) ->
      if S.mem q !written && not (S.mem a !written) then begin
        written := S.add a !written; true
      end else again) false !links);
  let fl = flows p in
  let enters = enters p fl and called = called p fl in
  List.iter (fun (x, s) ->
    if not (on_heap x || not (called s.owner) || (s.constant && not (S.mem x !written))) then
      try check_reentry p fl enters x s with Shared why -> note x why)
    (List.sort compare (Hashtbl.fold (fun x s l -> (x, s) :: l) p.sites []));
  until_stable (fun () ->
    List.fold_left (fun again (a, f, q) ->
      match Hashtbl.find_opt heap a, Hashtbl.find_opt heap q with
      | Some _, None -> note q "arrays on the heap are used as well"; true
      | None, Some why ->
          note a (Printf.sprintf "it is passed to '%s', where %s"
                    (Typing_core.shown (Srcloc.user_fun f)) why);
          true
      | _ -> again) false !links)

(* ---- the rewritten program ---- *)

let rec elem t =
  match Typing_unify.resolve t with
  | TArrStatic (t, _) | TMat (t, _, _) | TArray t -> elem t
  | t -> t

let param p (x, t) : (string * typ) option =
  match Hashtbl.find_opt p.sites x with
  | Some { kind = Cell; _ } -> if on_heap x then Some (x, t) else None
  | Some { kind = Row n; _ } when not (on_heap x) ->
      Some (x, TArrStatic (elem t, n))
  | Some { kind = Grid (m, n); _ } when not (on_heap x) ->
      Some (x, TMat (elem t, m, n))
  | _ ->
      match Typing_unify.resolve t with
      | TArrStatic (t, _) when on_heap x -> Some (x, TArray t)
      | TMat (t, _, _) when on_heap x -> Some (x, TArray (TArray t))
      | _ -> Some (x, t)

let rewrite (p : prog) (program : program) : program =
  let keep f args =
    match Hashtbl.find_opt p.funs f with
    | None -> args
    | Some (ps, _) ->
        List.filteri (fun i _ ->
          match List.nth_opt ps i with
          | Some q -> param p q <> None
          | None -> true) args in
  let rec go e =
    match map_sub go e with
    | App (f, args) -> App (f, keep f args)
    | Closure (f, caps) -> Closure (f, keep f caps)
    | e -> e in
  List.map (function
    | Fun (f, ps, t, b) -> Fun (f, List.filter_map (param p) ps, t, go b)
    | d -> d) program

(* An array literal given to an `arr[..]` parameter gets a name. What is
   evaluated before it still is. *)
let name_literals (program : program) : program =
  let params = Hashtbl.create 32 and count = ref 0 in
  List.iter (function
    | Fun (f, ps, _, _) -> Hashtbl.replace params f (List.map snd ps)
    | _ -> ()) program;
  let literal e = match strip_loc e with Array _ -> true | _ -> false in
  let atom e =
    match strip_loc e with
    | Int _ | Float _ | Bool _ | Char _ | Str _ | Var _ | Unit | Nil -> true
    | _ -> false in
  let rec go e =
    match map_sub go e with
    | App (f, args) as e when List.exists literal args ->
        let ts = Option.value (Hashtbl.find_opt params f) ~default:[] in
        let named i a =
          literal a
          && (match List.nth_opt ts i with Some t -> is_static t | None -> false) in
        let last =
          List.fold_left max (-1)
            (List.mapi (fun i a -> if named i a then i else -1) args) in
        let binds = ref [] in
        let args =
          List.mapi (fun i a ->
            if i > last || atom a then a
            else begin
              incr count;
              let x = Printf.sprintf "__lit%d" !count in
              binds := (x, a) :: !binds;
              Var x
            end) args in
        if !binds = [] then e
        else List.fold_left (fun e (x, a) -> Let (x, a, e)) (App (f, args)) !binds
    | e -> e in
  List.map (function
    | Fun (f, ps, t, b) -> Fun (f, ps, t, go b)
    | d -> d) program

(* A top-level array keeps its elements between runs, but the heap is
   emptied then, down to the string literals. So one of strings must stay as
   it is written: no store may reach it, whatever name it goes by there. *)
let check_tables (p : prog) : unit =
  let tables = Hashtbl.fold (fun g t l ->
    match t with TArrStatic (TString, _) -> g :: l | _ -> l)
    Typing_core.global_vals [] in
  if tables <> [] then begin
    let fl = flows ~tables p in
    let store a =
      match List.find_opt (fun g -> S.mem g (value_of p fl a)) tables with
      | None -> ()
      | Some g -> failwith (Printf.sprintf
          "this may store a string in the top-level array '%s', which cannot \
           change: strings made in a run are gone after it. Change a copy \
           (Array.copy %s) instead" (Srcloc.user_var g) (Srcloc.user_var g)) in
    let rec go e =
      (match e with
       | Loc (l, e) -> Srcloc.with_loc l (fun () -> go e)
       | App ("Array.set", a :: _) | IndexSet1 (a, _, _) -> store a
       | _ -> ());
      List.iter go (match e with Loc _ -> [] | e -> sub_exprs e) in
    List.iter (fun f -> go (snd (Hashtbl.find p.funs f))) p.order
  end

let run (program : program) : program =
  reset ();
  let program = name_literals program in
  let p = collect program in
  check_tables p;
  decide p;
  globals_on_heap :=
    List.filter_map (function
      | Val (g, _) when on_heap g -> Some g
      | _ -> None) program;
  rewrite p program

(* One line for each named ref or array on the heap. *)
let print_report (program : program) : unit =
  if not no_fixed then
    let p = collect program in
    let line kind x loc why =
      Printf.eprintf "[%s] %s%s: on the heap: %s\n%!" kind (Srcloc.user_var x)
        (match loc with
         | Some l -> " (" ^ Srcloc.to_string l ^ ")" | None -> "") why in
    List.iter (fun g -> line "array" g None (Hashtbl.find heap g))
      !globals_on_heap;
    Hashtbl.fold (fun x s l -> (s.loc, x, s) :: l) p.sites []
    |> List.sort compare
    |> List.iter (fun (loc, x, s) ->
         if on_heap x && not (String.starts_with ~prefix:"__" x) then
           line (if s.kind = Cell then "ref" else "array") x loc
             (Hashtbl.find heap x))
