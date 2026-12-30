(* warn.ml — compiler warnings (PRODUCTION_PLAN 1e).

   Printed on stderr as `file:line:col: warning: message [name]`, in
   source order, and never for an included file (its author's business,
   not the includer's). They change neither the output nor the exit code
   unless `-w error` is given. Which ones are on: `-w SPEC` (repeatable)
   or MCAML_WARN, a comma-separated list applied left to right of

     none | all | error | no-error | NAME | no-NAME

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
       | "no-error" -> { c with fatal = false }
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

let check_names (program : program) : t list =
  let out = ref [] in
  let add kind x fmt =
    Printf.ksprintf (fun msg ->
      out := { kind; loc = Srcloc.loc_of_name x; msg } :: !out) fmt in
  (* [bind kind scope xs body]: names used in [body] apart from [xs]. *)
  let rec bind ?(also = S.empty) kind scope xs body =
    List.iter (fun x ->
      if S.mem x scope && not (ignored x) then
        add Shadowing x "'%s' hides an earlier '%s'" x x) xs;
    let used = S.union also (go (S.union scope (S.of_list xs)) body) in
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
  and go_arms scope used arms =
    List.fold_left (fun u (p, b) ->
      S.union u (bind (Some Unused_variable) scope (pattern_binders p) b))
      used arms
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
    | LetFun (recursive, fs, b) ->
        let names = List.map (fun (n, _, _, _) -> n) fs in
        let inner =
          if recursive then S.union scope (S.of_list names) else scope in
        (* A local function used only by itself counts as unused. *)
        let bodies =
          List.map (fun (n, ps, _, b) ->
            let u = bind (Some Unused_parameter) inner (List.map fst ps) b in
            if recursive then S.remove n u else u) fs in
        let ub =
          bind (Some Unused_variable) scope names
            ~also:(if recursive then List.fold_left S.union S.empty bodies
                   else S.empty) b in
        List.fold_left (fun acc u ->
          S.union acc (if recursive then S.diff u (S.of_list names) else u))
          ub bodies
    | LetAnd (bs, b) ->
        let xs = List.concat_map (function
          | BPat (p, _) -> pattern_binders p
          | BFun (n, _, _, _) -> [n]) bs in
        List.fold_left (fun u b ->
          S.union u
            (match b with
             | BPat (_, e) -> go scope e
             | BFun (_, ps, _, b) ->
                 bind (Some Unused_parameter) scope (List.map fst ps) b))
          (bind (Some Unused_variable) scope xs b) bs
    | Sugar (Downto (i, hi, lo, b)) ->
        let u = S.union (go scope hi) (go scope lo) in
        S.union u (bind None scope [i] b)
    | Sugar (Function arms) -> go_arms scope S.empty arms
    | Match (s, arms) ->
        go_arms scope (go scope s) arms
    | App (f, es) ->
        List.fold_left (fun u a -> S.union u (go scope a)) (S.singleton f) es
    | e ->
        List.fold_left (fun u a -> S.union u (go scope a)) S.empty (sub_exprs e)
  in
  List.iter (function
    | Fun (_, ps, _, b) ->
        ignore (bind (Some Unused_parameter) S.empty (List.map fst ps) b)
    | Val (_, e) | Do (_, e) -> ignore (go S.empty e)
    | TypeDecl _ | RecordDecl _ | TypeAlias _ | TypeRec _ -> ()) program;
  !out

(* ---- definitions no entry reaches -------------------------------------- *)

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
    List.iter (function
      | Do (_, e) -> S.iter visit (mentions e)
      | _ -> ()) program;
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

(* What a command takes from whoever runs it, and what it passes on.
   [ctx] says whether the executor / position it starts with is one the
   program chose (true) or the ambient one, lost across a pause. *)
type ctx = { who : bool; where : bool }

let ambient = { who = false; where = false }

let scan_command (ctx : ctx) (cmd : string) : string option * ctx =
  let words =
    String.split_on_char ' ' cmd |> List.filter (fun w -> w <> "") in
  let words = match words with
    | w :: rest when w.[0] = '/' ->
        String.sub w 1 (String.length w - 1) :: rest
    | ws -> ws in
  let word_char c =
    (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')
    || (c >= '0' && c <= '9') || c = '_' in
  let has sub w =
    let n = String.length sub in
    let rec at i = i + n <= String.length w
                   && (String.sub w i n = sub || at (i + 1)) in
    at 0 in
  (* [@s] as a selector, not inside a word like mail@some.org *)
  let selects sel w =
    let n = String.length sel and len = String.length w in
    let rec at i =
      i + n <= len
      && ((String.sub w i n = sel
           && (i = 0 || not (word_char w.[i - 1]))
           && (i + n = len || not (word_char w.[i + n])))
          || at (i + 1)) in
    at 0 in
  let relative w = w <> "" && (w.[0] = '~' || w.[0] = '^') in
  let number w =
    w <> "" && (relative w || w.[0] = '-' || w.[0] = '.'
                || (w.[0] >= '0' && w.[0] <= '9')) in
  let need ?(text = false) c w =
    if (not c.who) && selects "@s" w then Some "@s"
    else if c.where then None
    else if (not text) && relative w then Some (String.make 1 w.[0])
    else if selects "@p" w then Some "@p"
    else if selects "@n" w then Some "@n"
    else if has "@" w && not (has "[x=" w || has ",x=" w) then
      List.find_opt (fun k -> has ("[" ^ k) w || has ("," ^ k) w)
        ["distance="; "dx="; "dy="; "dz="; "sort=nearest"; "sort=furthest"]
    else None in
  let first c ws = List.find_map (need c) ws in
  (* Commands that act on their executor or position without naming it. *)
  let implicit c ws =
    match ws with
    | ("tp" | "teleport") :: args
      when (not c.who)
           && (match args with [_] -> true | a :: _ -> number a | [] -> false)
      -> Some "its executor"
    | (["kill"] | ["clear"] | ["spawnpoint"] | ["gamemode"; _])
      when not c.who -> Some "its executor"
    | "trigger" :: _ when not c.who -> Some "its executor"
    | (["summon"; _] | ["particle"; _]) when not c.where ->
        Some "its position"
    | _ -> None in
  let rec take n = function
    | x :: tl when n > 0 -> let a, b = take (n - 1) tl in (x :: a, b)
    | l -> ([], l) in
  (* `execute` subcommands, up to `run`. *)
  let rec sub c ws =
    let args n rest after =
      let a, rest = take n rest in
      match first c a with
      | Some n -> (Some n, c)
      | None -> sub after rest in
    match ws with
    | [] -> (None, c)
    | "run" :: rest -> command c rest
    | "as" :: rest -> args 1 rest { c with who = true }
    | "on" :: _ when not c.who -> (Some "its executor", c)
    | "on" :: rest -> args 1 rest c
    | "at" :: rest -> args 1 rest { c with where = true }
    | "positioned" :: "as" :: rest -> args 1 rest { c with where = true }
    | "positioned" :: "over" :: _ when not c.where -> (Some "its position", c)
    | "positioned" :: "over" :: rest -> args 1 rest c
    | "positioned" :: rest -> args 3 rest { c with where = true }
    | "rotated" :: "as" :: rest -> args 1 rest c
    | "rotated" :: rest -> args 2 rest c
    | "facing" :: "entity" :: rest -> args 2 rest c
    | "facing" :: rest -> args 3 rest c
    | "summon" :: _ when not c.where -> (Some "its position", c)
    | "summon" :: rest -> args 1 rest { who = true; where = true }
    | w :: rest ->
        (match need c w with
         | Some n -> (Some n, c)
         | None -> sub c rest)
  and command c = function
    | "execute" :: rest -> sub c rest
    | "return" :: "run" :: rest -> command c rest
    | ws ->
        let text = match ws with
          | ("say" | "me" | "tellraw" | "title" | "msg" | "tell" | "w") :: _ ->
              true
          | _ -> false in
        ((match List.find_map (need ~text c) ws with
          | Some n -> Some n
          | None -> implicit c ws), c)
  in
  command ctx words

let needs_context (cmd : string) : string option =
  fst (scan_command ambient cmd)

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
   checkpoints: whatever a resume record leads to runs after a pause,
   with the ambient context lost. A function called under `execute as …
   at … run function` keeps the context that line gives it. A line is
   traced to its `cmd!` by its string's position (Codegen_cfg.wrap_line),
   so equal commands elsewhere are not confused with it. *)
let check_executor (files : (string * string list) list) : t list =
  let table = Hashtbl.create 64 in
  List.iter (fun (n, lines) -> Hashtbl.replace table n lines) files;
  let seen = Hashtbl.create 64 and hit = Hashtbl.create 8 in
  let rec visit ctx n =
    match Hashtbl.find_opt table n with
    | Some lines when not (Hashtbl.mem seen (n, ctx)) ->
        Hashtbl.add seen (n, ctx) ();
        List.iter (fun line ->
          let ctx =
            match Srcloc.loc_of_name line with
            | None -> ctx          (* the compiler's own: only guards *)
            | Some loc ->
                let need, after = scan_command ctx line in
                Option.iter (Hashtbl.replace hit loc) need;
                after in
          List.iter (visit ctx) (Dfe.refs_of_cmd line)) lines
    | _ -> () in
  List.iter (fun (_, lines) ->
    List.iter (fun l -> List.iter (visit ambient) (resume_targets l)) lines)
    files;
  Hashtbl.fold (fun loc need acc ->
    { kind = Lost_executor; loc = Some loc;
      msg = Printf.sprintf
        "this command uses %s, but it can run after a pause, and then the \
         server runs it from the world spawn instead of the player who \
         started the run; run it before the long part, or tag the player \
         and select them by tag" need } :: acc) hit []

(* ---- reporting ----------------------------------------------------------- *)

let enabled (c : config) (k : kind) : bool = List.mem k c.on

let select (c : config) ~(top_file : string) (ws : t list) : t list =
  List.filter (fun w ->
    List.mem w.kind c.on
    && (match w.loc with
        | Some l -> l.Srcloc.file = top_file
        | None -> false)) ws
  |> List.sort_uniq (fun a b ->
       (* all in one file, so line and column order them *)
       let key w = Option.map (fun l -> Srcloc.(l.line, l.col)) w.loc in
       compare (key a, a) (key b, b))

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
