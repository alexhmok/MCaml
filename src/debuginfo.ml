(* debuginfo.ml — MCAML_DEBUG_INFO=1 variable map (<out>/debuginfo.json).

   For every function, records which source variable each physical slot
   [$rN] holds at each `# file:line` marker. Regalloc reuses slots, so the
   map is per marker line, not per function: a source variable is listed
   at line L iff its vreg is live at an [IMark] for L — i.e. its value is
   valid when execution stops on that line (a gdb-on-optimized-code view:
   visible from the line after the definition through the last use).

   [record] is called from [Regalloc_cfg.alloc] after the assignment is
   computed and before operands are rewritten (vreg names are still the
   pre-allocation ones). It only reads; nothing here feeds back into a
   compiler decision, so output stays byte-identical (debug-info
   invariant).

   Source names: alpha renames every user binder [x] to [x_N] and records
   it in [Alpha.source_names]; inlining ([$in<N>_]) and unrolling
   ([$un<k>_]) prefix it. Anything else (knormal temps [$t…], SROA
   element slots, closure/SR synthetics) has no source name and is
   omitted. *)

type entry = {
  name : string;
  vreg : string;
  file : string;
  mutable lines : int list;
}

(* fname -> slot -> entries, in recording order. *)
let table : (string, (string, entry list ref) Hashtbl.t) Hashtbl.t =
  Hashtbl.create 64
let order : string list ref = ref []

(* Strip [$in<N>_] / [$un<k>_] prefixes (repeatedly: an inlined body can
   itself have been unrolled, and vice versa). *)
let rec strip_pass_prefix (v : string) : string =
  let try_prefix p =
    let lp = String.length p and n = String.length v in
    if n > lp && String.sub v 0 lp = p then begin
      let i = ref lp in
      while !i < n && v.[!i] >= '0' && v.[!i] <= '9' do incr i done;
      if !i > lp && !i < n && v.[!i] = '_' then
        Some (String.sub v (!i + 1) (n - !i - 1))
      else None
    end else None
  in
  match try_prefix "$in" with
  | Some r -> strip_pass_prefix r
  | None ->
    match try_prefix "$un" with
    | Some r -> strip_pass_prefix r
    | None -> v

let source_name (v : string) : string option =
  Hashtbl.find_opt Alpha.source_names (strip_pass_prefix v)

(* Call windows (3b) rename a function's slots after regalloc: rekey its
   recorded entries the same way. Order-preserving (Hashtbl rebuilt in
   the same fold order is irrelevant: [write] sorts slots). *)
let rebase (fname : string) (rw : string -> string) : unit =
  match Hashtbl.find_opt table fname with
  | None -> ()
  | Some slots ->
      let fresh = Hashtbl.create (Hashtbl.length slots) in
      Hashtbl.iter (fun k v -> Hashtbl.replace fresh (rw k) v) slots;
      Hashtbl.replace table fname fresh

let record (cfg : Cfg.cfg_func) (liv : Liveness.instr_liveness)
    ~(reachable : int -> bool) (slot_of : string -> string option) : unit =
  let slots : (string, entry list ref) Hashtbl.t = Hashtbl.create 16 in
  if not (Hashtbl.mem table cfg.fname) then order := cfg.fname :: !order;
  Hashtbl.replace table cfg.fname slots;
  Array.iter (fun (b : Cfg.block) ->
    if reachable b.label then
      List.iteri (fun i ins ->
        match ins with
        | Cfg.IMark l ->
            (* IMark neither defines nor uses: live after it = live at it. *)
            Liveness.VSet.iter (fun v ->
              match source_name v, slot_of v with
              | Some name, Some slot ->
                  let es =
                    match Hashtbl.find_opt slots slot with
                    | Some r -> r
                    | None -> let r = ref [] in Hashtbl.add slots slot r; r
                  in
                  (match List.find_opt
                           (fun e -> e.vreg = v && e.file = l.Srcloc.file) !es with
                   | Some e ->
                       if not (List.mem l.Srcloc.line e.lines) then
                         e.lines <- l.Srcloc.line :: e.lines
                   | None ->
                       es := !es @ [{ name; vreg = v; file = l.Srcloc.file;
                                      lines = [l.Srcloc.line] }])
              | _ -> ())
              liv.Liveness.per_instr.(b.label).(i)
        | _ -> ())
        b.instrs)
    cfg.blocks

(* ---- JSON output ---- *)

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

(* Sorted line list -> [[lo, hi], …] runs of consecutive lines. *)
let ranges (lines : int list) : (int * int) list =
  List.fold_left (fun acc l ->
    match acc with
    | (lo, hi) :: rest when l = hi + 1 -> (lo, l) :: rest
    | _ -> (l, l) :: acc)
    [] (List.sort_uniq compare lines)
  |> List.rev

let slot_index (s : string) : int =
  try int_of_string (String.sub s 2 (String.length s - 2))
  with _ -> max_int

let write ?(keep : (string -> bool) option)
    ~(text_type : string -> string option) (out_dir : string) : unit =
  let b = Buffer.create 4096 in
  Buffer.add_string b "{\n  \"version\": 1,\n  \"functions\": {";
  let fnames = List.rev !order in
  (* 4a: functions dead-function elimination dropped are omitted. *)
  let fnames =
    match keep with None -> fnames | Some k -> List.filter k fnames in
  List.iteri (fun fi fname ->
    let slots = Hashtbl.find table fname in
    Buffer.add_string b (if fi = 0 then "\n" else ",\n");
    Buffer.add_string b
      (Printf.sprintf "    %s: {\"slots\": {" (json_string fname));
    let keys =
      Hashtbl.fold (fun k _ acc -> k :: acc) slots []
      |> List.sort (fun a c -> compare (slot_index a, a) (slot_index c, c))
    in
    List.iteri (fun si slot ->
      let es = !(Hashtbl.find slots slot) in
      Buffer.add_string b (if si = 0 then "\n" else ",\n");
      Buffer.add_string b
        (Printf.sprintf "      %s: [" (json_string slot));
      List.iteri (fun ei e ->
        if ei > 0 then Buffer.add_string b ",\n        ";
        let rs = ranges e.lines
                 |> List.map (fun (lo, hi) -> Printf.sprintf "[%d, %d]" lo hi)
                 |> String.concat ", " in
        Buffer.add_string b
          (Printf.sprintf "{\"name\": %s, \"vreg\": %s, \"file\": %s, \"lines\": [%s]%s}"
             (json_string e.name) (json_string e.vreg)
             (json_string e.file) rs
             (match text_type (strip_pass_prefix e.vreg) with
              | Some t -> ", \"type\": " ^ json_string t
              | None -> "")))
        es;
      Buffer.add_string b "]")
      keys;
    Buffer.add_string b (if keys = [] then "}}" else "\n    }}"))
    fnames;
  Buffer.add_string b (if fnames = [] then "}" else "\n  }");
  let refs =
    Hashtbl.fold (fun x _ acc ->
      match text_type ("ref " ^ x) with
      | Some t -> (x, t) :: acc
      | None -> acc) Alpha.source_names []
    |> List.sort compare in
  if refs <> [] then
    Buffer.add_string b
      (Printf.sprintf ",\n  \"refs\": {%s}"
         (String.concat ", " (List.map (fun (x, t) ->
            json_string ("$ref_" ^ x) ^ ": " ^ json_string t) refs)));
  Buffer.add_string b "\n}\n";
  let oc = open_out (Filename.concat out_dir "debuginfo.json") in
  Buffer.output_buffer oc b;
  close_out oc

(* ---- marker tidying ---- *)

(* Drop source markers that mark nothing, per output file:
     - a marker followed by another marker before any command
       (e.g. the branch-head restatement cfg_build adds, superseded by
       the arm's own first line);
     - a marker with no command after it (an empty join block, the end
       of a tick_split chunk);
     - a marker for the location already in force in this file (only
       commands since the last kept marker, which named the same line).
   Commands are untouched, so the debug-minus-comments == default
   invariant is unaffected. Only `# ` lines are markers (codegen_cfg's
   IMark emission is the only source of them).

   An arm dispatch (`… function mcaml:<f>__arm<N>`, MCAML_OUTLINE_ARMS)
   forgets the location in force: the arm file's lines belong to the
   same logical frame, so after it returns the debugger's current line
   is whatever the arm last stopped at, and a following marker that
   restates this file's earlier line is NOT redundant (fib's base case
   restates line 32 after the outlined line-35 arm). *)
let is_arm_dispatch (c : string) : bool =
  (* "...function mcaml:<f>__arm<N>" with N all digits, at end of line *)
  let n = String.length c in
  let rec digits_start i =
    if i > 0 && c.[i - 1] >= '0' && c.[i - 1] <= '9' then digits_start (i - 1)
    else i in
  let d = digits_start n in
  let contains sub =
    let m = String.length sub in
    let rec go i = i + m <= n && (String.sub c i m = sub || go (i + 1)) in
    go 0 in
  d < n && d >= 5 && String.sub c (d - 5) 5 = "__arm"
  && contains "function mcaml:"

let tidy_markers (cmds : string list) : string list =
  let is_marker c = String.length c >= 2 && c.[0] = '#' && c.[1] = ' ' in
  let pending = ref None and in_force = ref None in
  List.fold_left (fun acc c ->
    if is_marker c then (pending := Some c; acc)
    else begin
      let acc =
        match !pending with
        | Some m when Some m <> !in_force -> in_force := Some m; m :: acc
        | _ -> acc
      in
      pending := None;
      if is_arm_dispatch c then in_force := None;
      c :: acc
    end) [] cmds
  |> List.rev
