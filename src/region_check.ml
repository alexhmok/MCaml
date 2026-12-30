(* region_check.ml — nothing allocated in a region may be reachable after it.

   A region frees every heap cell made inside it. Its result is checked by
   codegen; the other way out is a store: `r := [1]`, `a.(0) <- [1]` or
   `p.f <- [1]` where [r] / [a] / [p] was made before the region keeps the
   handle of a freed cell. Such stores are rejected, in the region's body and in every
   function it can reach.

   A store is fine if the value is a plain int / float / bool / char / unit,
   or if the ref, array or record is itself made inside (by `let x = ref ..`,
   `Array.make ..`, `{ .. }` in the body or in a reached function). A reached
   function may also have run before the region, so what it makes does not
   count if a closure that captures it can outlive that run
   (Storage.outlived): the closure may be the earlier run's. Anything whose type is not known here
   counts as a heap value, a type variable included: a polymorphic function
   may be called with one.

   Runs on the for_lift output after typing and before the zonk that turns
   open type variables into int. *)
open Ast
module S = Set.Make (String)

type scan = {
  mutable calls : S.t;              (* names called or closed over *)
  mutable applies : bool;           (* calls a function value *)
  mutable fresh : S.t;              (* refs / arrays made here *)
  mutable captured : S.t;           (* names captured by closures made here *)
  (* into what, the type of what is stored, where *)
  mutable stores : (expr * typ option * Srcloc.t option) list;
}

(* [e] without locations and type annotations, which mean nothing here. *)
let rec bare (e : expr) : expr =
  match e with Loc (_, e) | Annot (e, _) -> bare e | e -> e

let rec type_of (env : (string * typ) list) (e : expr) : typ option =
  let resolve = Option.map Typing_unify.resolve in
  match bare e with
  | Var x ->
      resolve (match List.assoc_opt x env with
        | Some t -> Some t
        | None -> Hashtbl.find_opt Typing_core.bind_types x)
  | Field (r, f) ->
      (match type_of env r with
       | Some (TAdt (n, args)) when Hashtbl.mem Typing_core.record_decls n ->
           resolve (List.assoc_opt f (Typing_unify.record_fields_at n args))
       | _ ->
           Option.map (fun (_, _, t) -> t)
             (Hashtbl.find_opt Typing_core.record_fields f))
  | Index1 (a, _) | Deref a ->
      (match type_of env a with
       | Some (TArray t | TArrStatic (t, _) | TRef t) ->
           Some (Typing_unify.resolve t)
       | Some (TMat (t, _, _)) -> Some (TArray t)
       | _ -> None)
  | _ -> None

let scan env (e : expr) : scan =
  let s = { calls = S.empty; applies = false; fresh = S.empty;
            captured = S.empty; stores = [] } in
  let store loc target place =
    s.stores <- (target, type_of env place, loc) :: s.stores in
  let rec go loc e =
    (match e with
     | App ("Array.set", t :: _) -> store loc t (Index1 (t, Unit))
     | App (f, _) ->
         if Hashtbl.mem Typing_core.fun_sigs f then s.calls <- S.add f s.calls
         else if Hashtbl.mem Typing_core.bind_types f || List.mem_assoc f env
         then s.applies <- true
     | Closure (f, caps) ->
         s.calls <- S.add f s.calls;
         List.iter (fun c -> match bare c with
           | Var x -> s.captured <- S.add x s.captured
           | _ -> ()) caps
     | Let (x, e1, _) ->
         (match bare e1 with
          | Ref _ | Array _ | Record _ | App ("Array.make", _) -> s.fresh <- S.add x s.fresh
          | _ -> ())
     | RefSet (t, _) -> store loc t (Deref t)
     | IndexSet1 (t, _, _) -> store loc t (Index1 (t, Unit))
     | FieldSet (t, f, _) -> store loc t (Field (t, f))
     | _ -> ());
    let loc = match e with Loc (l, _) -> Some l | _ -> loc in
    List.iter (go loc) (sub_exprs e)
  in
  go None e;
  s

let plain (t : typ option) : bool =
  match Option.map Typing_unify.resolve t with
  | Some (TInt | TFloat | TBool | TChar | TUnit) -> true
  | _ -> false

let check (program : program) : unit =
  let funs = Hashtbl.create 32 in
  List.iter (function
    | Fun (f, ps, _, body) -> Hashtbl.replace funs f (ps, body)
    | _ -> ()) program;
  let scans = Hashtbl.create 32 in
  let scan_fun f =
    match Hashtbl.find_opt scans f, Hashtbl.find_opt funs f with
    | Some s, _ -> Some s
    | None, None -> None
    | None, Some (ps, body) ->
        let s = scan ps body in
        Hashtbl.replace scans f s;
        Some s in
  (* every function that is ever a value: what an unknown call may reach *)
  let values = lazy (Hashtbl.fold (fun f _ acc -> f :: acc) funs []
    |> List.concat_map (fun f ->
         find_locs (function Closure _ -> true | _ -> false)
           (snd (Hashtbl.find funs f)))
    |> List.filter_map (function (Closure (g, _), _) -> Some g | _ -> None)) in
  let outlived = lazy (Storage.outlived program) in
  let check_region env body =
    let top = scan env body in
    let seen = Hashtbl.create 16 in
    let rec reach s =
      S.iter visit s.calls;
      if s.applies then List.iter visit (Lazy.force values)
    and visit f =
      if not (Hashtbl.mem seen f) then
        match scan_fun f with
        | None -> ()
        | Some s -> Hashtbl.add seen f s; reach s in
    reach top;
    let union field = Hashtbl.fold (fun _ s acc -> S.union (field s) acc)
        seen S.empty in
    let fresh = S.union top.fresh
        (S.diff (union (fun s -> s.fresh))
           (S.filter (Lazy.force outlived) (union (fun s -> s.captured)))) in
    let bad s =
      List.find_opt (fun (t, ty, _) ->
        not (plain ty)
        && (match bare t with Var x -> not (S.mem x fresh) | _ -> true))
        (List.rev s.stores) in
    let fail loc what =
      let raise_it () = failwith (Printf.sprintf
        "%s stores a heap value (a string, list, array, record, ...) in a \
         ref, array or record made outside the region: a region frees \
         everything allocated in it when it ends, so the stored value would \
         be gone. Do the store after the region, or make the ref, array or \
         record inside it" what) in
      match loc with
      | Some l -> Srcloc.with_loc l raise_it
      | None -> raise_it () in
    (match bad top with
     | Some (_, _, loc) -> fail loc "this region"
     | None -> ());
    List.sort compare (Hashtbl.fold (fun f s acc -> (f, s) :: acc) seen []
                       |> List.map fst)
    |> List.iter (fun f ->
         match bad (Hashtbl.find seen f) with
         | None -> ()
         | Some (_, _, loc) ->
             if Srcloc.is_lifted f then fail loc "code run in a region"
             else fail loc (Printf.sprintf "'%s', called from a region,"
                              (Srcloc.user_fun f)))
  in
  List.iter (function
    | Fun (_, ps, _, body) ->
        List.iter (function
          | (Region (_, b), _) -> check_region ps b
          | _ -> ())
          (find_locs (function Region _ -> true | _ -> false) body)
    | _ -> ()) program
