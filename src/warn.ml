(* warn.ml — compiler warnings (PRODUCTION_PLAN 1e).

   Printed on stderr as `file:line:col: warning: message [name]`, in
   source order, and never for an included file (its author's business,
   not the includer's). They change neither the output nor the exit code
   unless `-w error` is given. Which ones are on: `-w SPEC` (repeatable)
   or MCAML_WARN, a comma-separated list applied left to right of

     none | all | error | NAME | no-NAME

   Names, with their default:
     unused-variable    on   a `let` or pattern name never used
     unused-definition  on   with an entry set (`pub`, -e): a function or
                             val no entry reaches
     lost-executor      on   a cmd! that needs @s / ~ / ^ but may run
                             after a pause, when the server runs it
     unused-parameter   off  a function or lambda parameter never used
     shadowing          off  a name hiding a local of the same name

   A name starting with `_` is never reported. *)

open Ast
module S = Set.Make (String)

type kind =
  | Unused_variable | Unused_definition | Lost_executor
  | Unused_parameter | Shadowing

type t = { kind : kind; loc : Srcloc.t option; msg : string }

let names = [
  "unused-variable", Unused_variable;
  "unused-definition", Unused_definition;
  "lost-executor", Lost_executor;
  "unused-parameter", Unused_parameter;
  "shadowing", Shadowing;
]

let name_of k = fst (List.find (fun (_, k') -> k' = k) names)
let default = [Unused_variable; Unused_definition; Lost_executor]

type config = { on : kind list; fatal : bool }

let default_config = { on = default; fatal = false }

(* Apply one SPEC ([opt] names its origin in the error message). *)
let configure (opt : string) (c : config) (spec : string) : config =
  let remove k l = List.filter (fun k' -> k' <> k) l in
  String.split_on_char ',' spec
  |> List.map String.trim
  |> List.filter (fun w -> w <> "")
  |> List.fold_left (fun c w ->
       match w with
       | "none" -> { c with on = [] }
       | "all" -> { c with on = List.map snd names }
       | "error" -> { c with fatal = true }
       | _ ->
           let off = String.starts_with ~prefix:"no-" w in
           let n = if off then String.sub w 3 (String.length w - 3) else w in
           (match List.assoc_opt n names with
            | Some k when off -> { c with on = remove k c.on }
            | Some k -> { c with on = k :: remove k c.on }
            | None ->
                failwith
                  (Printf.sprintf
                     "mcaml: %s: unknown warning '%s' (known: none, all, \
                      error, %s, and no-NAME)" opt w
                     (String.concat ", " (List.map fst names))))) c

(* ---- unused and shadowing names (parsed program, source names) -------- *)

let ignored x = x = "" || x.[0] = '_'

let rec pattern_binders (p : pattern) : string list =
  match p with
  | PWild | PInt _ | PNil -> []
  | PVar x -> [x]
  | PCtor (_, ps) | PTuple ps -> List.concat_map pattern_binders ps
  | PRecord fs -> List.concat_map (fun (_, p) -> pattern_binders p) fs
  | PCons (a, b) -> pattern_binders a @ pattern_binders b

let check_names (program : program) : t list =
  let out = ref [] in
  let add kind x fmt =
    Printf.ksprintf (fun msg ->
      out := { kind; loc = Srcloc.loc_of_name x; msg } :: !out) fmt in
  (* [bind kind scope xs body]: names used in [body] apart from [xs]. *)
  let rec bind kind scope xs body =
    List.iter (fun x ->
      if S.mem x scope && not (ignored x) then
        add Shadowing x "'%s' hides an earlier '%s'" x x) xs;
    let used = go (S.union scope (S.of_list xs)) body in
    List.iter (fun x ->
      if not (S.mem x used || ignored x) then
        match kind with
        | Some Unused_parameter ->
            add Unused_parameter x "parameter '%s' is never used" x
        | Some k ->
            add k x "'%s' is never used (name it _ or _%s if that is \
                     intended)" x x
        | None -> ()) xs;
    S.diff used (S.of_list xs)
  (* The names [e] uses that it does not bind itself. *)
  and go scope e : S.t =
    match e with
    | Var x -> S.singleton x
    | Let (x, a, b) ->
        let ua = go scope a in
        S.union ua (bind (Some Unused_variable) scope [x] b)
    | For (i, lo, hi, b) ->
        let u = S.union (go scope lo) (go scope hi) in
        (* `for i` just to repeat something is normal *)
        S.union u (bind None scope [i] b)
    | Lambda (ps, b) ->
        bind (Some Unused_parameter) scope (List.map fst ps) b
    | Match (s, arms) ->
        List.fold_left (fun u (p, b) ->
          S.union u (bind (Some Unused_variable) scope (pattern_binders p) b))
          (go scope s) arms
    | App (f, es) ->
        List.fold_left (fun u a -> S.union u (go scope a)) (S.singleton f) es
    | e ->
        List.fold_left (fun u a -> S.union u (go scope a)) S.empty (sub_exprs e)
  in
  List.iter (function
    | Fun (_, ps, _, b) ->
        ignore (bind (Some Unused_parameter) S.empty (List.map fst ps) b)
    | Val (_, e) -> ignore (go S.empty e)
    | TypeDecl _ | RecordDecl _ -> ()) program;
  !out

(* ---- definitions no entry reaches -------------------------------------- *)

let rec commands (e : expr) : string list =
  match e with
  | Command c -> [c]
  | e -> List.concat_map commands (sub_exprs e)

(* Every name mentioned, bound or not: over-approximates uses, so a
   local with a function's name can only hide a warning. *)
let rec mentions (e : expr) : S.t =
  let own = match e with
    | Var x | App (x, _) -> S.singleton x
    | Command c -> S.of_list (Dfe.refs_of_cmd c)
    | _ -> S.empty in
  List.fold_left (fun u a -> S.union u (mentions a)) own (sub_exprs e)

let check_definitions ~(entries : string list) (program : program) : t list =
  if entries = [] then [] else begin
    let body = Hashtbl.create 32 in
    List.iter (function
      | Fun (n, _, _, b) | Val (n, b) -> Hashtbl.replace body n b
      | _ -> ()) program;
    let seen = Hashtbl.create 32 in
    let rec visit n =
      match Hashtbl.find_opt body n with
      | Some b when not (Hashtbl.mem seen n) ->
          Hashtbl.add seen n ();
          S.iter visit (mentions b)
      | _ -> () in
    List.iter visit entries;
    List.filter_map (fun d ->
      let report what n =
        if Hashtbl.mem seen n || ignored n then None
        else Some { kind = Unused_definition; loc = Srcloc.loc_of_name n;
                    msg = Printf.sprintf
                      "%s '%s' is not used by any entry function, so it is \
                       left out" what n } in
      match d with
      | Fun (n, _, _, _) -> report "function" n
      | Val (n, _) -> report "val" n
      | _ -> None) program
  end

(* ---- commands that lose their executor across a pause ------------------- *)

(* What a command needs from whoever runs it: "@s", "~", … — [None] if
   nothing. An `execute` that sets the executor (`as`, `on`) or position
   (`at`, `positioned`) itself needs nothing of that kind afterwards. *)
let needs_context (cmd : string) : string option =
  let words =
    String.split_on_char ' ' cmd |> List.filter (fun w -> w <> "") in
  let has sub w =
    let n = String.length sub in
    let rec at i = i + n <= String.length w
                   && (String.sub w i n = sub || at (i + 1)) in
    at 0 in
  let starts w c = w <> "" && w.[0] = c in
  let rec scan ~free_text ~who ~where = function
    | [] -> None
    | ("as" | "on") :: sel :: rest ->
        (match need ~free_text ~who ~where sel with
         | Some n -> Some n
         | None -> scan ~free_text ~who:true ~where rest)
    | ("at" | "positioned") :: sel :: rest ->
        (match need ~free_text ~who ~where sel with
         | Some n -> Some n
         | None -> scan ~free_text ~who ~where:true rest)
    | "run" :: rest -> command ~who ~where rest
    | w :: rest ->
        (match need ~free_text ~who ~where w with
         | Some n -> Some n
         | None -> scan ~free_text ~who ~where rest)
  and need ~free_text ~who ~where w =
    if (not who) && has "@s" w then Some "@s"
    else if where then None
    else if (not free_text) && starts w '~' then Some "~"
    else if (not free_text) && starts w '^' then Some "^"
    else if has "@p" w then Some "@p"
    else if has "@n" w then Some "@n"
    else if has "distance=" w then Some "distance="
    else None
  (* `as`/`at` are subcommands only inside `execute`. *)
  and command ~who ~where = function
    | "execute" :: rest -> scan ~free_text:false ~who ~where rest
    | ws ->
        let free_text = match ws with
          | ("say" | "me" | "tellraw" | "title" | "msg" | "tell" | "w") :: _ ->
              true
          | _ -> false in
        List.find_map (need ~free_text ~who ~where) ws
  in
  let words = match words with
    | w :: rest when starts w '/' ->
        String.sub w 1 (String.length w - 1) :: rest
    | ws -> ws in
  command ~who:false ~where:false words

(* The names X of `{k:"X"` resume records in a line. *)
let resume_targets (line : string) : string list =
  let key = "{k:\"" in
  let n = String.length key and len = String.length line in
  let rec go i acc =
    if i + n > len then acc
    else if String.sub line i n = key then
      match String.index_from_opt line (i + n) '"' with
      | Some j -> go j (String.sub line (i + n) (j - i - n) :: acc)
      | None -> acc
    else go (i + 1) acc in
  go 0 []

(* [files] is the scheduler's final output, so this follows the real
   checkpoints: whatever a resume record leads to runs after a pause.
   [owner] maps a file to the user function it came from. A command is
   matched by its text; of several identical ones in a function the last
   is reported. *)
let check_executor ~(owner : string -> string option)
    (program : program) (files : (string * string list) list) : t list =
  let sites =
    List.concat_map (function
      | Fun (f, _, _, b) ->
          List.filter_map (fun c ->
            Option.map (fun need -> (c, f, need)) (needs_context c))
            (commands b)
      | _ -> []) program in
  if sites = [] then [] else begin
    let table = Hashtbl.create 64 in
    List.iter (fun (n, lines) -> Hashtbl.replace table n lines) files;
    let seen = Hashtbl.create 64 in
    let rec visit n =
      match Hashtbl.find_opt table n with
      | Some lines when not (Hashtbl.mem seen n) ->
          Hashtbl.add seen n ();
          List.iter (fun l -> List.iter visit (Dfe.refs_of_cmd l)) lines
      | _ -> () in
    List.iter (fun (_, lines) ->
      List.iter (fun l -> List.iter visit (resume_targets l)) lines) files;
    let hit = Hashtbl.create 8 in
    List.iter (fun (file, lines) ->
      if Hashtbl.mem seen file then
        List.iter (fun line ->
          let same =
            List.filter (fun (c, _, _) -> String.ends_with ~suffix:c line)
              sites in
          let same = match owner file with
            | Some f when List.exists (fun (_, g, _) -> g = f) same ->
                List.filter (fun (_, g, _) -> g = f) same
            | _ -> same in
          let last = Hashtbl.create 4 in
          List.iter (fun (c, f, need) -> Hashtbl.replace last (c, f) (c, need))
            same;
          Hashtbl.iter (fun _ (c, need) ->
            Hashtbl.replace hit (Srcloc.loc_of_name c) need) last) lines)
      files;
    Hashtbl.fold (fun loc need acc ->
      { kind = Lost_executor; loc;
        msg = Printf.sprintf
          "this command uses %s, but it can run after a pause, and then the \
           server runs it from the world spawn instead of the player who \
           started the run; run it before the long part, or tag the player \
           and select them by tag" need } :: acc) hit []
  end

(* ---- reporting ----------------------------------------------------------- *)

let select (c : config) ~(top_file : string) (ws : t list) : t list =
  List.filter (fun w ->
    List.mem w.kind c.on
    && (match w.loc with
        | Some l -> l.Srcloc.file = top_file
        | None -> false)) ws
  |> List.sort_uniq (fun a b ->
       match a.loc, b.loc with
       | Some x, Some y ->
           let c = Srcloc.compare x y in
           if c <> 0 then c else compare a b
       | _ -> compare a b)

let to_string (w : t) : string =
  Printf.sprintf "warning: %s [%s]" w.msg (name_of w.kind)

let report (c : config) ~(top_file : string) (ws : t list) : unit =
  let ws = select c ~top_file ws in
  List.iter (fun w ->
    Printf.eprintf "%s%s\n"
      (match w.loc with Some l -> Srcloc.to_string l ^ ": " | None -> "")
      (to_string w)) ws;
  if c.fatal && ws <> [] then begin
    Printf.eprintf "mcaml: stopped because of warnings (-w error)\n";
    exit 2
  end
