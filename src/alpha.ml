(* alpha.ml *)
open Ast

module M = Map.Make(String)

let counter = ref 0

(* Renamed binder -> source name, for MCAML_DEBUG_INFO's variable map
   (debuginfo.ml). Read-only bookkeeping: never consulted by a pass. *)
let source_names : (string, string) Hashtbl.t = Hashtbl.create 256

let new_name x =
  incr counter;
  let n = Printf.sprintf "%s_%d" x !counter in
  if Srcloc.debug_info then Hashtbl.replace source_names n x;
  n

(* Validate that a top-level `val` or `fun` binder name is a valid
   Minecraft resource location path segment: `[a-z_][a-z0-9_]*`.

   MCaml's lexer accepts `[a-zA-Z_][a-zA-Z0-9_]*` for identifiers, but
   codegen uses top-level binder names directly as:
     - function file names       (<fun>.mcfunction, <val>_get.mcfunction,
                                  <val>_set.mcfunction, <fun>_callN.mcfunction,
                                  <fun>__forN__body.mcfunction, …)
     - storage paths             (mcaml:heap __g_<val>)
     - init-helper dispatches    (/function mcaml:init etc.)

   Real Minecraft's `/function` command parser rejects any character
   outside `[a-z0-9/._-]` in the resource location path and bails out
   with a cryptic "expected whitespace to end one argument, but found
   trailing data" error. Silently-dropped macro getters are the
   classic failure mode: `__g_X_get.mcfunction` won't load, dynamic
   array reads become no-ops, the matmul output reads as zero, and
   the compiled model produces garbage under real Minecraft while
   sim.py (which uses Python dict lookups) keeps working.

   This check fails fast at compile time with a specific error so the
   user doesn't discover the breakage only after packaging and
   loading the datapack.

   Let-bound names and function parameters are NOT validated here —
   those only surface inside scoreboard slot names (`$ref_<name>_<N>`)
   and scoreboard player names accept any non-whitespace char. *)
let validate_toplevel_name kind name =
  let is_valid_rest c =
    (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9') || c = '_'
  in
  let is_valid_first c =
    (c >= 'a' && c <= 'z') || c = '_'
  in
  if String.length name = 0 then
    failwith (Printf.sprintf "top-level %s has an empty name" kind)
  else if not (is_valid_first name.[0]) then
    failwith (Printf.sprintf
      "top-level %s '%s': name must start with [a-z_] to produce a \
       valid Minecraft resource location. The /function command parser \
       accepts [a-z0-9_./-] only and silently drops functions with any \
       uppercase character. Rename '%s' to something like '%s'."
      kind name name (String.lowercase_ascii name))
  else
    String.iter (fun c ->
      if not (is_valid_rest c) then
        failwith (Printf.sprintf
          "top-level %s '%s': name must be [a-z0-9_] only, but contains \
           '%c'. Minecraft /function parser rejects it. Rename '%s' to \
           something like '%s'."
          kind name c name (String.lowercase_ascii name))
    ) name

(* Rename a parameter list, threading each fresh binder into the env.
   Shared by Lambda (in [g]) and top-level Fun (in [h]). fold_right, so
   [new_name] mints counters in reverse param order — both call sites
   always did this; preserved because the _N suffixes are observable in
   emitted slot names. *)
let rename_params env params =
  List.fold_right (fun (p, t) (ps, acc_env) ->
    let p' = new_name p in
    ((p', t) :: ps, M.add p p' acc_env)
  ) params ([], env)

(* The top-level `let` (no `rec`) being renamed, if any. *)
let not_rec : string option ref = ref None

let check_rec x =
  if !not_rec = Some x then
    Srcloc.at_name x (fun () ->
      failwith (Printf.sprintf
        "'%s' is used in its own definition: write `let rec %s`" x x))

(* Rename Expressions *)
let rec g env e =
  match e with
  | Var x ->
      Var (match M.find_opt x env with
           | Some x' -> Srcloc.rename_use ~src:x x'
           | None -> check_rec x; x)
  | Let (x, e1, e2) ->
      let x' = new_name x in
      let env' = M.add x x' env in
      Let (x', g env e1, g env' e2)
  
  (* Recursive Boilerplate *)
  | Int i -> Int i | Float f -> Float f | Bool b -> Bool b | Str s -> Str s
  | Selector s -> Selector s | Coord(x,y,z) -> Coord(x,y,z) | Command c -> Command c
  | BinOp(op, e1, e2) -> BinOp(op, g env e1, g env e2)
  | If(c, e1, e2) -> If(g env c, g env e1, g env e2)
  | Seq(e1, e2) -> Seq(g env e1, g env e2)
  (* Phase F: rename the callee too when it resolves as a local binder
     (a HOF's own function-typed parameter, or a let-bound lambda alias)
     so typing's value-application check (which looks the RENAMED name
     up in its scheme env) can find it. Falls back to the untouched
     name otherwise — exactly today's behavior — so this is a no-op for
     every existing call to a genuine top-level function: top-level Fun
     names are never added to [env] (only Let/For/Match/param binders
     are), so [f] can only be found here if it shadows a local. *)
  | App(f, args) ->
      let f = match M.find_opt f env with
        | Some f' -> Srcloc.rename_use ~src:f f'
        | None -> check_rec f; f in
      App (f, List.map (g env) args)
  | Apply (f, args) -> let f = g env f in Apply (f, List.map (g env) args)
  | Lambda (params, body) ->
      let (params', env') = rename_params env params in
      Lambda (params', g env' body)
  | Closure (fname, caps) -> Closure (fname, List.map (g env) caps)
  | When (c, b) -> let c = g env c in When (c, g env b)
  | LetFun (recursive, fs, e2) ->
      let rec dup = function
        | (n, _, _, _) :: rest ->
            List.iter (fun (m, _, _, _) ->
              if m = n then
                Srcloc.at_name m (fun () ->
                  failwith (Printf.sprintf
                    "'%s' is defined twice in the same `let rec`" m))) rest;
            dup rest
        | [] -> () in
      dup fs;
      let names = List.map (fun (n, _, _, _) -> (n, new_name n)) fs in
      let env' =
        List.fold_left (fun m (n, n') -> M.add n n' m) env names in
      let inner = if recursive then env' else env in
      let fs =
        List.map2 (fun (_, n') (_, ps, t, b) ->
          let (ps', benv) = rename_params inner ps in
          (n', ps', t, g benv b)) names fs in
      LetFun (recursive, fs, g env' e2)
  | Annot (e, t) -> Annot (g env e, t)
  (* Every right side is renamed in the outer scope; the new names are
     distinct, so nesting the bindings then changes nothing. *)
  | LetAnd (bs, body) ->
      let names = List.concat_map (function
        | BPat (p, _) -> check_dup_binders p; pattern_binders p
        | BFun (n, _, _, _) -> [n]) bs in
      let rec dup = function
        | x :: rest ->
            (match List.find_opt (( = ) x) rest with
             | Some y ->
                 Srcloc.at_name y (fun () ->
                   failwith (Printf.sprintf
                     "'%s' is bound twice in the same `let .. and ..`" y))
             | None -> dup rest)
        | [] -> () in
      dup names;
      let bs, env' =
        List.fold_left (fun (bs, env') b ->
          match b with
          | BPat (p, e) ->
              let e = g env e in
              let p, env' = rename_pattern env' p in
              (BPat (p, e) :: bs, env')
          | BFun (n, ps, t, b) ->
              let n' = new_name n in
              let ps, benv = rename_params env ps in
              (BFun (n', ps, t, g benv b) :: bs, M.add n n' env')) ([], env) bs in
      List.fold_left (fun body b ->
        match b with
        | BPat (PVar x, e) -> Let (x, e, body)
        | BPat (PWild, e) -> Let (new_name "_", e, body)
        | BPat (PAnnot (PVar x, t), e) -> Let (x, Annot (e, t), body)
        | BPat (PAnnot (PWild, TUnit), e) -> Seq (Annot (e, TUnit), body)
        | BPat (p, e) -> Match (e, [ (p, body) ])
        | BFun f -> LetFun (false, [ f ], body)) (g env' body) bs
  | Sugar _ -> failwith "internal error: surface syntax reached alpha"
  | Array elems -> Array (List.map (g env) elems)
  | Index1 (e, i) -> Index1 (g env e, g env i)
  | Index2 (e, i, j) -> Index2 (g env e, g env i, g env j)
  | IndexSet1 (a, i, v) -> IndexSet1 (g env a, g env i, g env v)
  | IndexSet2 (a, i, j, v) -> IndexSet2 (g env a, g env i, g env j, g env v)
  | Unit -> Unit
  | Ref e -> Ref (g env e)
  | Deref e -> Deref (g env e)
  (* Parser produces RefSet for every `:=`. An Index1/Index2 on the
     LHS is really an indexed assignment — rewrite it here so downstream
     passes only see the dedicated IndexSet1/IndexSet2 nodes. *)
  | RefSet (r, v) ->
      (match Ast.strip_loc r with
       | Index1 (a, i) -> IndexSet1 (g env a, g env i, g env v)
       | Index2 (a, i, j) -> IndexSet2 (g env a, g env i, g env j, g env v)
       | _ -> RefSet (g env r, g env v))
  | Loc (l, e) -> Srcloc.with_loc l (fun () -> Loc (l, g env e))
  | Nil -> Nil
  | Cons (h, t) -> Cons (g env h, g env t)
  | Tuple es -> Tuple (List.map (g env) es)
  | Record fields ->
      Record (List.map (fun (f, e) -> (f, g env e)) fields)
  | Field (e, f) -> Field (g env e, f)
  | Region (tr, e) -> Region (tr, g env e)   (* share tr so typing's write is visible downstream *)
  (* Phase D: pattern variables are binders — rename them like Let/For
     binders so `let r = 5 in match e with Circle(r) -> r` resolves the
     body's r to the pattern binding, not the outer let. *)
  | Match (e, arms) ->
      let e' = g env e in
      let arms' = List.map (fun (p, body) ->
        (* Duplicate binders (`Square(w, w)`) must be caught HERE:
           renaming gives every PVar a fresh name, so after alpha the
           duplication is invisible to typing. *)
        check_dup_binders p;
        let (p', env') = rename_pattern env p in
        (p', g env' body)) arms in
      Match (e', arms')
  | For (i, lo, hi, body) ->
      let i' = new_name i in
      let env' = M.add i i' env in
      For (i', g env lo, g env hi, g env' body)

and check_dup_binders p =
  (* The alternatives of an or-pattern must bind the same names. *)
  let rec check_or p =
    match p with
    | PWild | PInt _ | PNil | PVar _ -> ()
    | PCtor (_, ps) | PTuple ps -> List.iter check_or ps
    | PRecord fields -> List.iter (fun (_, q) -> check_or q) fields
    | PCons (a, b) -> check_or a; check_or b
    | PAs (q, _) | PAnnot (q, _) -> check_or q
    | POr ps ->
        List.iter check_dup_binders ps;
        let first = pattern_binders (List.hd ps) in
        List.iter (fun q ->
          let mine = pattern_binders q in
          let missing xs ys = List.find_opt (fun x -> not (List.mem x ys)) xs in
          match missing first mine, missing mine first with
          | None, None -> ()
          | Some x, _ | None, Some x ->
              Srcloc.at_name x (fun () ->
                failwith (Printf.sprintf
                  "variable '%s' is bound on only one side of a `|` pattern" x)))
          (List.tl ps)
  in
  check_or p;
  let names = List.sort compare (List.rev (pattern_binders p)) in
  let rec dup = function
    | a :: b :: _ when a = b -> Some a
    | _ :: rest -> dup rest
    | [] -> None
  in
  match dup names with
  | Some x ->
      Srcloc.at_name x (fun () ->
        failwith (Printf.sprintf
          "pattern binds variable '%s' more than once" x))
  | None -> ()

and rename_pattern env p =
  match p with
  | PWild -> (PWild, env)
  | PInt i -> (PInt i, env)
  | PVar x ->
      let x' = new_name x in
      (PVar x', M.add x x' env)
  | PCtor (c, ps) ->
      let (ps', env') = rename_pattern_list env ps in
      (PCtor (c, ps'), env')
  | PTuple ps ->
      let (ps', env') = rename_pattern_list env ps in
      (PTuple ps', env')
  | PRecord fields ->
      let (fs_rev, env') =
        List.fold_left (fun (acc, e) (f, p) ->
          let (p', e') = rename_pattern e p in
          ((f, p') :: acc, e')) ([], env) fields
      in
      (PRecord (List.rev fs_rev), env')
  | PNil -> (PNil, env)
  | PCons (ph, pt) ->
      let (ph', env') = rename_pattern env ph in
      let (pt', env'') = rename_pattern env' pt in
      (PCons (ph', pt'), env'')
  | PAs (p, x) ->
      let (p', env') = rename_pattern env p in
      let x' = new_name x in
      (PAs (p', x'), M.add x x' env')
  | PAnnot (p, t) -> let (p', env') = rename_pattern env p in (PAnnot (p', t), env')
  | POr [] -> (p, env)
  | POr (p :: ps) ->
      (* Later alternatives reuse the first one's new names. *)
      let (p', env') = rename_pattern env p in
      let rec reuse q =
        let use x = Srcloc.rename_use ~src:x (M.find x env') in
        match q with
        | PWild | PInt _ | PNil -> q
        | PVar x -> PVar (use x)
        | PCtor (c, ps) -> PCtor (c, List.map reuse ps)
        | PTuple ps -> PTuple (List.map reuse ps)
        | PRecord fs -> PRecord (List.map (fun (f, q) -> (f, reuse q)) fs)
        | PCons (a, b) -> PCons (reuse a, reuse b)
        | POr ps -> POr (List.map reuse ps)
        | PAs (q, x) -> PAs (reuse q, use x)
        | PAnnot (q, t) -> PAnnot (reuse q, t)
      in
      (POr (p' :: List.map reuse ps), env')

(* Rename a sub-pattern list left-to-right, threading the env. *)
and rename_pattern_list env ps =
  let (ps_rev, env') =
    List.fold_left (fun (acc, e) p ->
      let (p', e') = rename_pattern e p in
      (p' :: acc, e')) ([], env) ps
  in
  (List.rev ps_rev, env')

(* Rename Definitions (Top Level) *)
let h env d =
  match d with
  | TypeDecl _ | RecordDecl _ | TypeAlias _ | TypeRec _ | Do _ -> d
      (* Phase D: type declarations bind no runtime names; ctor-name
         validation (Capitalized, unique) happens at registration in
         typing.ml where the error messages have full context. *)
  | Val (name, e) ->
      Srcloc.at_name name (fun () -> validate_toplevel_name "val" name);
      Val (name, g env e) (* We don't rename global values in this MVP *)
  | Fun (name, params, ret, body) ->
      Srcloc.at_name name (fun () -> validate_toplevel_name "fun" name);
      (* 1. Rename parameters *)
      let (params', env') = rename_params env params in

      (* 2. Rename body using new param names *)
      not_rec := if List.memq name !nonrec_funs then Some name else None;
      Fun.protect ~finally:(fun () -> not_rec := None) (fun () ->
        Fun (name, params', ret, g env' body))

(* Restart binder numbering (language server re-analysis). *)
let reset () =
  counter := 0;
  nonrec_funs := [];
  Hashtbl.reset source_names
