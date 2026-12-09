(* manifest.ml — <out>/manifest.json: what the compiled program offers to
   the outside world, for tools that wrap a build (tools/pack_datapack.py
   --launcher builds its in-game menu from it).

   Written on every successful compile, next to the .mcfunction files,
   with no "Generated" line on stdout (like debuginfo.json), so stdout and
   every .mcfunction file are unchanged. Shape (version 1):

     {"version": 1,
      "entries": [{"name": "fib", "file": "fib",
                   "params": [{"name": "n", "type": "int"}],
                   "returns": "int", "public": true, "schedules": []}, …],
      "scheduled": ["loop", "loop__cont1", …],
      "tick_counters": ["$tick_iters_loop", …],
      "globals_init": "__globals_init" | null}

   - entries: every user-written top-level function that has a file of its
     own in the output, in source order. Compiler-synthesized functions
     (for-loop helpers, lambdas, monomorphized clones) are not listed;
     array-parameter templates have no file and are not listed either.
     Parameter names are the source names, types are the zonked types.
     Types print as int/bool/float/unit, and every other type by its kind
     (array, matrix, ref, list, tuple, adt, fun, selector, pos).
     `public` = no other function calls it (SPEC §19.5). `schedules` = the
     functions a run of it may `schedule` (tick_split continuations,
     tick_guard yields): when one of them is still pending after the call
     returns, the run continues on later ticks and `$ret` is not its
     result (SPEC §20). Most loops only yield past the per-tick budget, so
     a non-empty list means "may", not "will".
   - scheduled: every function some file `schedule`s, final (layout) names:
     `schedule clear` on all of them stops every multi-tick run.
   - tick_counters: every `$tick_iters_<f>` holder, to reset after a stop. *)

let json_string (s : string) : string =
  let b = Buffer.create (String.length s + 2) in
  Buffer.add_char b '"';
  String.iter (fun c ->
    match c with
    | '"' -> Buffer.add_string b "\\\""
    | '\\' -> Buffer.add_string b "\\\\"
    | '\n' -> Buffer.add_string b "\\n"
    | c when Char.code c < 0x20 ->
        Buffer.add_string b (Printf.sprintf "\\u%04x" (Char.code c))
    | c -> Buffer.add_char b c) s;
  Buffer.add_char b '"';
  Buffer.contents b

let rec type_name (t : Ast.typ) : string =
  match t with
  | Ast.TInt -> "int"
  | Ast.TBool -> "bool"
  | Ast.TFloat -> "float"
  | Ast.TUnit -> "unit"
  | Ast.TSelector -> "selector"
  | Ast.TPos -> "pos"
  | Ast.TArrStatic _ | Ast.TArrDyn _ -> "array"
  | Ast.TMat _ -> "matrix"
  | Ast.TRef _ -> "ref"
  | Ast.TList _ -> "list"
  | Ast.TTuple _ -> "tuple"
  | Ast.TAdt _ -> "adt"
  | Ast.TFun _ -> "fun"
  | Ast.TVar { contents = Some t } -> type_name t
  | Ast.TVar { contents = None } | Ast.TParam _ -> "int"

let is_name_char c =
  match c with
  | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '/' | '.' | '-' -> true
  | _ -> false

(* Every [mcaml:<name>] token on a line, in order. Storage ids
   ([storage mcaml:heap]) come out too; callers look names up in the file
   table, where they never match. *)
let refs_of_line (line : string) : string list =
  let pre = "mcaml:" in
  let pl = String.length pre and n = String.length line in
  let out = ref [] in
  let i = ref 0 in
  while !i + pl <= n do
    if String.sub line !i pl = pre then begin
      let j = ref (!i + pl) in
      while !j < n && is_name_char line.[!j] do incr j done;
      out := String.sub line (!i + pl) (!j - !i - pl) :: !out;
      i := !j
    end else incr i
  done;
  List.rev !out

let starts_with s p =
  String.length s >= String.length p
  && String.sub s 0 (String.length p) = p

(* The function a `schedule function mcaml:<f> …` command names, if any;
   the command may sit behind an `execute … run` prefix. *)
let scheduled_of_line (line : string) : string option =
  let key = "schedule function mcaml:" in
  let kl = String.length key and n = String.length line in
  let rec find i =
    if i + kl > n then None
    else if String.sub line i kl = key then begin
      let j = ref (i + kl) in
      while !j < n && is_name_char line.[!j] do incr j done;
      Some (String.sub line (i + kl) (!j - i - kl))
    end else find (i + 1)
  in
  if starts_with line "#" then None else find 0

let tick_counters_of_line (line : string) : string list =
  let key = "$tick_iters_" in
  let kl = String.length key and n = String.length line in
  let out = ref [] in
  let i = ref 0 in
  while !i + kl <= n do
    if String.sub line !i kl = key then begin
      let j = ref (!i + kl) in
      while !j < n && line.[!j] <> ' ' do incr j done;
      out := String.sub line !i (!j - !i) :: !out;
      i := !j
    end else incr i
  done;
  !out

let dedup (xs : string list) : string list =
  let seen = Hashtbl.create 16 in
  List.filter (fun x ->
    if Hashtbl.mem seen x then false else (Hashtbl.add seen x (); true)) xs

let write ~(out_dir : string)
    ~(entries : (string * (string * Ast.typ) list * Ast.typ * bool) list)
    ~(files : (string * string list) list) : unit =
  let table : (string, string list) Hashtbl.t = Hashtbl.create 64 in
  List.iter (fun (f, cmds) -> Hashtbl.replace table f cmds) files;
  (* The functions scheduled by any file reachable from [entry] over
     mcaml: references, in discovery order. *)
  let schedules_from (entry : string) : string list =
    let seen = Hashtbl.create 32 in
    let out = ref [] in
    let rec go = function
      | [] -> ()
      | f :: rest when Hashtbl.mem seen f -> go rest
      | f :: rest ->
          Hashtbl.add seen f ();
          let cmds = Option.value ~default:[] (Hashtbl.find_opt table f) in
          List.iter (fun l ->
            match scheduled_of_line l with
            | Some t -> out := t :: !out
            | None -> ()) cmds;
          go (List.filter (Hashtbl.mem table) (List.concat_map refs_of_line cmds)
              @ rest)
    in
    go [entry];
    dedup (List.rev !out)
  in
  let all_lines = List.concat_map snd files in
  let scheduled =
    dedup (List.filter_map scheduled_of_line all_lines) in
  let counters =
    dedup (List.concat_map tick_counters_of_line all_lines)
    |> List.sort compare in
  let b = Buffer.create 1024 in
  Buffer.add_string b "{\n  \"version\": 1,\n  \"entries\": [";
  let listed =
    List.filter (fun (name, _, _, _) -> Hashtbl.mem table name) entries in
  List.iteri (fun k (name, params, ret, public) ->
    if k > 0 then Buffer.add_char b ',';
    Buffer.add_string b "\n    {";
    Buffer.add_string b
      (Printf.sprintf "\"name\": %s, \"file\": %s, \"params\": ["
         (json_string name) (json_string name));
    List.iteri (fun i (p, t) ->
      if i > 0 then Buffer.add_string b ", ";
      Buffer.add_string b
        (Printf.sprintf "{\"name\": %s, \"type\": %s}"
           (json_string p) (json_string (type_name t)))) params;
    Buffer.add_string b
      (Printf.sprintf "], \"returns\": %s, \"public\": %b, \"schedules\": [%s]}"
         (json_string (type_name ret)) public
         (String.concat ", " (List.map json_string (schedules_from name))))
  ) listed;
  if listed <> [] then Buffer.add_string b "\n  ";
  let str_list xs = String.concat ", " (List.map json_string xs) in
  Buffer.add_string b
    (Printf.sprintf "],\n  \"scheduled\": [%s],\n  \"tick_counters\": [%s],\n"
       (str_list scheduled) (str_list counters));
  Buffer.add_string b
    (Printf.sprintf "  \"globals_init\": %s\n}\n"
       (if Hashtbl.mem table "__globals_init"
        then json_string "__globals_init" else "null"));
  let oc = open_out (Filename.concat out_dir "manifest.json") in
  Buffer.output_buffer oc b;
  close_out oc
