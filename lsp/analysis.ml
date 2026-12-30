(* analysis.ml — the language server's view of one document.

   [analyze ~path text] runs the compiler front end exactly as main.ml
   does up to typing (include expansion -> lex -> parse -> alpha ->
   partial_app -> for_lift -> typing) and returns:

   - diagnostics, from the located errors (Srcloc.loc_of_exn) the
     compiler already produces — the server only re-formats them;
   - an identifier index for hover and go-to-definition.

   The index needs no compiler support beyond the read-only
   [Typing_core.on_bind] hook. Identifier positions come from a wrapper
   around [Lexer.read]: the string an ID token carries is the very
   string object the parser stores in the AST ([Var s], [Let (s, …)],
   params, pattern vars), so a table keyed by PHYSICAL string identity
   recovers each name's position although value atoms carry no [Loc].
   Alpha renaming keeps the tree shape, so walking the parsed and the
   alpha-renamed program side by side maps every source occurrence to
   its unique alpha name: a use resolves to the binder with the same
   alpha name, and the typing hook gives that name a type.

   Everything the front end keeps in globals is reset first, so one
   process can analyze edit after edit ([reset]). *)

open Ast

(* 0-based line / character, as LSP counts (characters = bytes: MCaml
   source is ASCII in practice). *)
type range = { l0 : int; c0 : int; l1 : int; c1 : int }

type severity = Error | Warning
type diagnostic = { range : range; message : string; severity : severity }

type occurrence = {
  orange : range;
  alpha : string;      (* alpha-renamed name (= source name if unbound) *)
  binder : bool;       (* this occurrence binds the name *)
}

type t = {
  diagnostics : diagnostic list;
  occurrences : occurrence list;
  (* alpha name -> rendered type, for locals and top-level names *)
  types : (string, string) Hashtbl.t;
  (* top-level fun / val name -> (file, range of its name at the
     definition); the file may be an included one *)
  toplevel : (string, string * range) Hashtbl.t;
}

(* ---- front-end state ------------------------------------------------ *)

let reset () =
  Srcloc.reset ();
  Alpha.reset ();
  Partial_app.reset ();
  For_lift.reset ();
  Typing.reset ();
  Knormal.reset ()

(* ---- positions -------------------------------------------------------- *)

let lines_of text = Array.of_list (String.split_on_char '\n' text)

let is_ident_char c =
  (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')
  || (c >= '0' && c <= '9') || c = '_' || c = '\''

(* Range starting at a 1-based compiler location in [path]: the word
   there, or one character. A location in another (included) file is
   reported on the first line, its own position named in the message. *)
let range_at lines ~path (l : Srcloc.t) : range option =
  if l.Srcloc.file <> path then None
  else begin
    let line = max 0 (l.Srcloc.line - 1) and c0 = max 0 (l.Srcloc.col - 1) in
    let s = if line < Array.length lines then lines.(line) else "" in
    let c1 = ref c0 in
    while !c1 < String.length s && is_ident_char s.[!c1] do incr c1 done;
    let c1 = if !c1 = c0 then c0 + 1 else !c1 in
    Some { l0 = line; c0; l1 = line; c1 }
  end

let whole_first_line lines =
  let n = if Array.length lines > 0 then String.length lines.(0) else 0 in
  { l0 = 0; c0 = 0; l1 = 0; c1 = max 1 n }

let diag lines ~path (loc : Srcloc.t option) (msg : string) : diagnostic =
  match loc with
  | Some l ->
      (match range_at lines ~path l with
       | Some r -> { range = r; message = msg; severity = Error }
       | None ->
           { range = whole_first_line lines;
             message = Srcloc.to_string l ^ ": " ^ msg;
             severity = Error })
  | None ->
      { range = whole_first_line lines; message = msg; severity = Error }

(* ---- identifier positions (physical string identity) ----------------- *)

let loc_of_id = Srcloc.loc_of_name

(* ---- the side-by-side walk -------------------------------------------- *)

type walk = {
  lines : string array;
  path : string;
  mutable occs : occurrence list;
  for_vars : (string, unit) Hashtbl.t;
}

let note w ~binder (src : string) (alpha : string) =
  match loc_of_id src with
  | None -> ()
  | Some l ->
      (match range_at w.lines ~path:w.path l with
       | Some r ->
           (* the token is exactly the source name *)
           let r = { r with c1 = r.c0 + String.length src } in
           w.occs <- { orange = r; alpha; binder } :: w.occs
       | None -> ())

let children = Ast.sub_exprs

let rec zip_pat w (p : pattern) (q : pattern) =
  match p, q with
  | PVar x, PVar y -> note w ~binder:true x y
  | PCtor (_, ps), PCtor (_, qs) | PTuple ps, PTuple qs
    when List.length ps = List.length qs -> List.iter2 (zip_pat w) ps qs
  | PCons (a, b), PCons (c, d) -> zip_pat w a c; zip_pat w b d
  | PAs (p, x), PAs (q, y) -> zip_pat w p q; note w ~binder:true x y
  | PAnnot (p, _), PAnnot (q, _) -> zip_pat w p q
  | POr (p :: ps), POr (q :: qs) when List.length ps = List.length qs ->
      zip_pat w p q;
      (* later alternatives mention the first one's variables *)
      let rec again p q =
        match p, q with
        | PVar x, PVar y -> note w ~binder:false x y
        | PCtor (_, ps), PCtor (_, qs) | PTuple ps, PTuple qs
        | POr ps, POr qs -> List.iter2 again ps qs
        | PCons (a, b), PCons (c, d) -> again a c; again b d
        | PRecord fs, PRecord gs ->
            List.iter2 (fun (_, a) (_, b) -> again a b) fs gs
        | PAs (p, x), PAs (q, y) -> again p q; note w ~binder:false x y
        | PAnnot (p, _), PAnnot (q, _) -> again p q
        | _ -> () in
      List.iter2 again ps qs
  | PRecord fs, PRecord gs when List.length fs = List.length gs ->
      List.iter2 (fun (_, a) (_, b) -> zip_pat w a b) fs gs
  | _ -> ()

let rec zip w (pre : expr) (post : expr) =
  match pre, post with
  | Loc (_, a), Loc (_, b) -> zip w a b
  | Var x, Var y -> note w ~binder:false x y
  | Let (x, a1, a2), Let (y, b1, b2) ->
      note w ~binder:true x y; zip w a1 b1; zip w a2 b2
  | App (f, xs), App (g, ys) when List.length xs = List.length ys ->
      note w ~binder:false f g; List.iter2 (zip w) xs ys
  | Lambda (ps, a), Lambda (qs, b) when List.length ps = List.length qs ->
      List.iter2 (fun (p, _) (q, _) -> note w ~binder:true p q) ps qs;
      zip w a b
  | LetFun (_, fs, a), LetFun (_, gs, b) when List.length fs = List.length gs ->
      List.iter2 (fun (f, ps, _, a) (g, qs, _, b) ->
        note w ~binder:true f g;
        List.iter2 (fun (p, _) (q, _) -> note w ~binder:true p q) ps qs;
        zip w a b) fs gs;
      zip w a b
  (* alpha nests the bindings of `let .. and ..`, the first outermost *)
  | LetAnd ([], a), b -> zip w a b
  | LetAnd (BPat (p, a) :: rest, body), post ->
      (match p, post with
       | PVar x, Let (y, b, post) ->
           note w ~binder:true x y; zip w a b; zip w (LetAnd (rest, body)) post
       | PAnnot (PVar x, _), Let (y, Annot (b, _), post) ->
           note w ~binder:true x y; zip w a b; zip w (LetAnd (rest, body)) post
       | PWild, Let (_, b, post)
       | PAnnot (PWild, TUnit), Seq (Annot (b, _), post) ->
           zip w a b; zip w (LetAnd (rest, body)) post
       | p, Match (b, [ (q, post) ]) ->
           zip_pat w p q; zip w a b; zip w (LetAnd (rest, body)) post
       | _ -> ())
  | LetAnd (BFun f :: rest, body), LetFun (r, [ g ], post) ->
      zip w (LetFun (r, [ f ], Unit)) (LetFun (r, [ g ], Unit));
      zip w (LetAnd (rest, body)) post
  | For (i, a1, a2, a3), For (j, b1, b2, b3) ->
      note w ~binder:true i j; Hashtbl.replace w.for_vars j ();
      zip w a1 b1; zip w a2 b2; zip w a3 b3
  | Match (a, arms), Match (b, arms') when List.length arms = List.length arms'
    ->
      zip w a b;
      List.iter2 (fun (p, a) (q, b) -> zip_pat w p q; zip w a b) arms arms'
  (* alpha rewrites `a[i] := v` into the dedicated IndexSet nodes *)
  | RefSet (r, v), (IndexSet1 _ | IndexSet2 _) ->
      (match strip_loc r, post with
       | Index1 (a, i), IndexSet1 (a', i', v') ->
           zip w a a'; zip w i i'; zip w v v'
       | Index2 (a, i, j), IndexSet2 (a', i', j', v') ->
           zip w a a'; zip w i i'; zip w j j'; zip w v v'
       | _ -> ())
  | _ ->
      let cs = children pre and ds = children post in
      if List.length cs = List.length ds then List.iter2 (zip w) cs ds

let zip_def w toplevel (pre : def) (post : def) =
  let top name =
    match loc_of_id name with
    | Some l ->
        let line = max 0 (l.Srcloc.line - 1) and c0 = max 0 (l.Srcloc.col - 1) in
        let r = { l0 = line; c0; l1 = line; c1 = c0 + String.length name } in
        Hashtbl.replace toplevel name (l.Srcloc.file, r);
        if l.Srcloc.file = w.path then
          w.occs <- { orange = r; alpha = name; binder = true } :: w.occs
    | None -> ()
  in
  match pre, post with
  | Fun (n, ps, _, a), Fun (_, qs, _, b) when List.length ps = List.length qs ->
      top n;
      List.iter2 (fun (p, _) (q, _) -> note w ~binder:true p q) ps qs;
      zip w a b
  | Val (n, a), Val (_, b) -> top n; zip w a b
  | _ -> ()

(* ---- the pipeline ------------------------------------------------------ *)

(* main.ml's collect_globals, one val at a time so a rejection is
   located at the val's name (main.ml reports it unlocated). *)
let register_globals toplevel_loc program =
  List.iter (function
    | Val (name, _) as d ->
        (match toplevel_loc name with
         | Some l -> Srcloc.with_loc l (fun () -> ignore (Global_vals.collect [d]))
         | None -> ignore (Global_vals.collect [d]))
    | _ -> ()) program

let analyze ~(path : string) (text : string) : t =
  reset ();
  let lines = lines_of text in
  let types : (string, string) Hashtbl.t = Hashtbl.create 64 in
  let toplevel : (string, string * range) Hashtbl.t = Hashtbl.create 16 in
  let w = { lines; path; occs = []; for_vars = Hashtbl.create 8 } in
  let bound : (string * typ) list ref = ref [] in
  Typing_core.on_bind := (fun n t -> bound := (n, t) :: !bound);
  let lexbuf = ref (Lexing.from_string "") in
  let lex_loc () = Some (Srcloc.of_lexpos !lexbuf.Lexing.lex_start_p) in
  let final_program = ref [] in
  (* Types are rendered right after typing, before main.ml's zonk
     (which destructively defaults residual tvars to int) — or, when
     analysis stops earlier, from whatever unification reached. *)
  let rendered = ref false in
  let render () =
    if not !rendered then begin
      rendered := true;
      Typing_core.on_bind := (fun _ _ -> ());
      let show t = try Typing_unify.string_of_typ t with _ -> "?" in
      (* Later bindings win: the real typing pass runs after for_lift's
         degraded oracle and binds the same alpha names. *)
      List.iter (fun (n, t) -> Hashtbl.replace types n (show t))
        (List.rev !bound);
      Hashtbl.iter (fun n () -> Hashtbl.replace types n "int") w.for_vars;
      List.iter (function
        | Fun (_, params, _, _) ->
            List.iter (fun (p, t) -> Hashtbl.replace types p (show t)) params
        | _ -> ()) !final_program;
      (* Local functions: their helper's type without the captures. *)
      List.iter (fun (n, helper, caps) ->
        match Hashtbl.find_opt Typing.fun_sigs helper with
        | Some (ps, r) ->
            Hashtbl.replace types n
              (show (TFun (List.filteri (fun i _ -> i >= caps) ps, r)))
        | None -> ()) (For_lift.local_functions ());
      (* Names no local binder claims: top-level functions and vals (of
         this document or an included one). *)
      List.iter (fun o ->
        let name = o.alpha in
        if not (Hashtbl.mem types name) then
          match Hashtbl.find_opt Typing.fun_sigs name with
          | Some (ps, r) -> Hashtbl.replace types name (show (TFun (ps, r)))
          | None ->
              (match Hashtbl.find_opt Typing_core.global_vals name with
               | Some t -> Hashtbl.replace types name (show t)
               | None -> ())) w.occs
    end
  in
  let diagnostics =
    try
      let source, line_map =
        Source_include.expand_with_map ~dir:(Filename.dirname path) ~file:path
          text
      in
      Srcloc.set_line_map line_map;
      Srcloc.set_default_file path;
      lexbuf := Lexing.from_string source;
      let parsed = Parser.prog Token_locs.read !lexbuf in
      List.iter (function
        | Fun ("init", _, _, _) ->
            failwith
              "mcaml: function name 'init' is reserved by the datapack packager"
        | _ -> ()) parsed;
      let core = Desugar.run parsed in
      let program = List.map (Alpha.h Alpha.M.empty) core in
      List.iter2 (zip_def w toplevel) core program;
      Typing.register_types program;
      Typing.register_ground_sigs program;
      let program = Partial_app.run program in
      let program = For_lift.run program in
      final_program := program;
      Typing.build_sigs program;
      register_globals loc_of_id program;
      List.iter (function
        | Fun (name, params, ret, body)
          when not (For_lift.is_synthetic_name name) ->
            Typing.type_fun_def ~extra_env:(For_lift.ref_captures_of name)
              name params ret body
        | _ -> ()) program;
      render ();
      (* main.ml's zonk + Phase 1c lowering (knormal -> tco -> cfg_build):
         knormal rejects many shapes typing accepts (non-ref deref,
         indexing a non-array-bound value, ...). The CFGs are dropped:
         the whole-program passes after this only raise internal errors. *)
      let program = List.map (function
        | Fun (name, params, ret, body) ->
            Fun (name,
                 List.map (fun (n, t) -> (n, Typing.zonk_default t)) params,
                 Typing.zonk_default ret, Erase.expr body)
        | d -> d) program
      in
      Knormal.seed_ref_env program;
      List.iter (fun d -> ignore (Codegen.compile_def_to_cfg d)) program;
      (* Warnings that need no whole-program pass, once it all compiles
         (lost-executor and unused-definition only come from ./mcaml). *)
      Warn.check_names parsed
      |> Warn.select Warn.default_config ~top_file:path
      |> List.map (fun w ->
           { (diag lines ~path w.Warn.loc (Warn.to_string w))
             with severity = Warning })
    with
    | Lexer.SyntaxError m -> [diag lines ~path (lex_loc ()) ("Lexer: " ^ m)]
    | Parser.Error ->
        let tok = Lexing.lexeme !lexbuf in
        let msg =
          if tok = "" then "Parser Error: unexpected end of input"
          else Printf.sprintf "Parser Error: unexpected '%s'" tok
        in
        [diag lines ~path (lex_loc ()) msg]
    | Typing.Error m as e ->
        [diag lines ~path (Srcloc.loc_of_exn e) ("Type Error: " ^ m)]
    | Failure m as e -> [diag lines ~path (Srcloc.loc_of_exn e) m]
    | e ->
        [diag lines ~path (Srcloc.loc_of_exn e)
           ("internal compiler error: " ^ Printexc.to_string e)]
  in
  render ();
  { diagnostics; occurrences = w.occs; types; toplevel }

(* ---- queries ------------------------------------------------------------ *)

let occurrence_at (a : t) ~line ~character : occurrence option =
  let hit o =
    o.orange.l0 = line && o.orange.c0 <= character
    && character <= o.orange.c1
  in
  (* prefer a strict hit (cursor inside, not just after) *)
  match List.find_opt (fun o -> hit o && character < o.orange.c1)
          a.occurrences with
  | Some o -> Some o
  | None -> List.find_opt hit a.occurrences

(* (file, range) of the binder; [None] for the file means this
   document. *)
let definition (a : t) (o : occurrence) : (string option * range) option =
  match List.find_opt (fun o' -> o'.binder && o'.alpha = o.alpha)
          a.occurrences with
  | Some b -> Some (None, b.orange)
  | None ->
      Option.map (fun (f, r) -> (Some f, r))
        (Hashtbl.find_opt a.toplevel o.alpha)

(* Source text of an occurrence (alpha names carry a _N suffix). *)
let hover (a : t) (lines : string array) (o : occurrence) : string option =
  match Hashtbl.find_opt a.types o.alpha with
  | None -> None
  | Some ty ->
      let r = o.orange in
      let name =
        if r.l0 < Array.length lines
           && r.c1 <= String.length lines.(r.l0)
        then String.sub lines.(r.l0) r.c0 (r.c1 - r.c0)
        else o.alpha
      in
      Some (Printf.sprintf "%s : %s" name ty)
