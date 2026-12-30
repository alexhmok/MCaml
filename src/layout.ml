(* MCAML_NESTED_FILES=1: nested datapack layout.

   Every pass up to and including dedupe works on FLAT file names
   ([fib_call1], [fib__arm0], [main__for3__body__cont2], [cons_head],
   …) — they double as scoreboard holder suffixes ([$tick_iters_<file>])
   and as dedupe keys, and keeping them flat is what makes the flag-off
   build byte-identical by construction. This module runs once, between
   dedupe and write, and moves every file to a path under
   [data/mcaml/function/]:

     <fn>                   user (source-level) function   → <fn>
     <fn>_call<N>           non-tail call helper          → <fn>/call<N>
     <fn>__body             LICM wrapper body             → <fn>/body
     <fn>__arm<N>           outlined guarded arm          → <fn>/arm<N>
     <file>__cont<N>        tick_split continuation       → <path of file>/cont<N>
     <file>__yield          tick_guard yield path         → <path of file>/yield
     <src>__<rest>          lifted / specialized function → <src>/<rest>
                            (for_lift [__for<N>], [__lam<N>], monomorphize
                            [__<aids>]; <src> = the longest user function
                            name it extends)
     shared runtime helper  cons_head, obj_tag, pool and per-aid getters /
                            setters, region helpers, apply, apply_dispatch_<k>
                                                          → rt/<name>
     __globals_init                                       → __globals_init

   i.e. the nested path is the flat name with each compiler-introduced
   separator turned into '/'. Arms stay flat inside their function's
   folder ([fib/arm3], never [fib/arm0/arm3]): the outliner numbers arms
   per function, so names are already unique, and depth stays bounded
   (function / helper / cont). Classification is by PROVENANCE, not by
   parsing names: [register_function_files] sees exactly the files one
   function's codegen produced, so anything that is not [fname] or
   [fname] + a private suffix is a shared helper; main.ml registers the
   synthesized runtime files explicitly; conts and tick_guard's yield
   files are the only files [finalize] meets unregistered. Every [function mcaml:NAME] reference
   (plain, [with storage …], [return run …], [schedule …]) is rewritten
   through the same table. Function names are never macro-substituted
   ([apply_dispatch_<k>] targets are literal), so the token rewrite sees
   every call edge.

   Collisions: the user function name [rt] is reserved while nested
   (it would share the runtime folder); and a flat name registered with
   two different paths (e.g. a user function literally named
   [cons_head] or [f_call1] next to the compiler's helper of that name)
   is an error — in the flat layout those silently share one file. *)

let enabled () = Sys.getenv_opt "MCAML_NESTED_FILES" = Some "1"

let rt_dir = "rt"

(* flat name -> nested path (no extension) *)
let table : (string, string) Hashtbl.t = Hashtbl.create 256
let user_fns : (string, unit) Hashtbl.t = Hashtbl.create 64

(* Provenance, recorded whatever the flag (dead-function elimination
   reads it): flat file name -> the function whose codegen produced it
   as its own main file or private helper ([_call<N>], [__body],
   [__arm<N>]). Shared helpers have no owner. *)
let owners : (string, string) Hashtbl.t = Hashtbl.create 256

let set_user_functions names =
  Hashtbl.reset table;
  Hashtbl.reset user_fns;
  Hashtbl.reset owners;
  if enabled () then List.iter (fun n ->
    if n = rt_dir then
      failwith
        "mcaml: function name 'rt' is reserved under MCAML_NESTED_FILES=1 \
         (it would share the rt/ runtime-helper folder)";
    Hashtbl.replace user_fns n ()) names

let register flat path =
  match Hashtbl.find_opt table flat with
  | Some p when p <> path ->
      failwith
        (Printf.sprintf
           "mcaml: file name '%s' is both %s and %s — a function name \
            collides with a compiler-generated helper; rename the function"
           flat p path)
  | Some _ -> ()
  | None -> Hashtbl.add table flat path

let starts_with ~prefix s =
  String.length s >= String.length prefix
  && String.sub s 0 (String.length prefix) = prefix

let is_digits s =
  s <> "" && String.for_all (fun c -> c >= '0' && c <= '9') s

(* [fn_path g]: a user function stays at the root; a lifted or
   specialized one ([<src>__<rest>]) moves under its source function's
   folder. Longest match, so user functions [a] and [a__b] own
   [a__for1] and [a__b__for1] respectively. *)
let fn_path g =
  if Hashtbl.mem user_fns g then g
  else begin
    let best = ref None in
    Hashtbl.iter (fun u () ->
      let p = u ^ "__" in
      if starts_with ~prefix:p g && String.length g > String.length p then
        match !best with
        | Some b when String.length b >= String.length u -> ()
        | _ -> best := Some u) user_fns;
    match !best with
    | Some u ->
        let lu = String.length u + 2 in
        u ^ "/" ^ String.sub g lu (String.length g - lu)
    | None -> g
  end

(* The private helper component for [n] produced by [fname]'s codegen,
   if [n] is one: [_call<N>] / [__arm<N>] / [__body]. *)
let private_component fname n =
  let lf = String.length fname in
  if not (starts_with ~prefix:fname n) then None
  else
    let r = String.sub n lf (String.length n - lf) in
    let after p = String.sub r (String.length p) (String.length r - String.length p) in
    if r = "__body" then Some "body"
    else if starts_with ~prefix:"_call" r && is_digits (after "_call")
    then Some ("call" ^ after "_call")
    else if starts_with ~prefix:"__arm" r && is_digits (after "__arm")
    then Some ("arm" ^ after "__arm")
    else None

let register_function_files fname (files : (string * string list) list) =
  List.iter (fun (n, _) ->
    if (n = fname || private_component fname n <> None)
       && not (Hashtbl.mem owners n)
    then Hashtbl.add owners n fname) files;
  if enabled () then begin
    let base = fn_path fname in
    List.iter (fun (n, _) ->
      if n = fname then register n base
      else
        match private_component fname n with
        | Some c -> register n (base ^ "/" ^ c)
        | None -> register n (rt_dir ^ "/" ^ n)) files
  end

let register_rewrite ~base n =
  let rest =
    let lb = String.length base + 2 in
    String.sub n lb (String.length n - lb) in
  (match Hashtbl.find_opt owners base with
   | Some f when not (Hashtbl.mem owners n) -> Hashtbl.add owners n f
   | _ -> ());
  if enabled () then begin
    let path =
      (match Hashtbl.find_opt table base with Some p -> p | None -> base)
      ^ "/" ^ rest in
    Hashtbl.iter (fun f p ->
      if p = path && f <> n then
        failwith (Printf.sprintf
          "MCAML_REWRITES: '%s' and '%s' would both be the file %s" n f p)) table;
    register n path
  end

let register_shared files =
  if enabled () then
    List.iter (fun (n, _) -> register n (rt_dir ^ "/" ^ n)) files

let register_root files =
  if enabled () then List.iter (fun (n, _) -> register n n) files

(* The function owning flat file [n]: its own registration, or for a
   tick_split continuation [<parent>__cont<N>] the parent's owner. *)
let rec owner n =
  match Hashtbl.find_opt owners n with
  | Some f -> Some f
  | None ->
      let needle = "__cont" in
      let ln = String.length needle in
      let rec scan i =
        if i < 0 then None
        else if String.sub n i ln = needle
             && is_digits (String.sub n (i + ln) (String.length n - i - ln))
        then owner (String.sub n 0 i)
        else scan (i - 1)
      in
      scan (String.length n - ln)

(* [<parent>__cont<N>] with a registered parent. *)
let cont_path n =
  let needle = "__cont" in
  let ln = String.length needle in
  let rec scan i =
    if i < 0 then None
    else if String.sub n i ln = needle
         && is_digits (String.sub n (i + ln) (String.length n - i - ln))
    then
      match Hashtbl.find_opt table (String.sub n 0 i) with
      | Some p -> Some (p ^ "/cont" ^ String.sub n (i + ln) (String.length n - i - ln))
      | None -> None
    else scan (i - 1)
  in
  scan (String.length n - ln)

(* [<parent>__yield] (tick_guard) with a registered parent. *)
let yield_path n =
  let suf = "__yield" in
  let ls = String.length suf and ln = String.length n in
  if ln > ls && String.sub n (ln - ls) ls = suf then
    match Hashtbl.find_opt table (String.sub n 0 (ln - ls)) with
    | Some p -> Some (p ^ "/yield")
    | None -> None
  else None

let is_name_char c =
  (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')
  || (c >= '0' && c <= '9') || c = '_'

(* Rewrite every [function mcaml:NAME] whose NAME is an emitted file.
   Unknown names (e.g. a user [cmd!] naming a function outside this
   program) are left alone. *)
let rec rewrite_cmd cmd = rewrite_records (rewrite_fn_refs cmd)

(* MCAML_YIELD_UNWIND resume records name the function to run next as
   data ([{k:"NAME"}], dispatched through a `$(k)` macro), so they need
   the nested path too. *)
and rewrite_records cmd =
  let needle = "{k:\"" in
  let ln = String.length needle in
  let len = String.length cmd in
  let buf = Buffer.create (len + 16) in
  let rec go i =
    if i > len - ln then Buffer.add_substring buf cmd i (len - i)
    else if String.sub cmd i ln = needle then begin
      Buffer.add_string buf needle;
      let j = ref (i + ln) in
      while !j < len && is_name_char cmd.[!j] do incr j done;
      let name = String.sub cmd (i + ln) (!j - i - ln) in
      Buffer.add_string buf
        (match Hashtbl.find_opt table name with Some p -> p | None -> name);
      go !j
    end else begin
      Buffer.add_char buf cmd.[i];
      go (i + 1)
    end
  in
  go 0;
  Buffer.contents buf

and rewrite_fn_refs cmd =
  let needle = "function mcaml:" in
  let ln = String.length needle in
  let len = String.length cmd in
  let buf = Buffer.create (len + 16) in
  let rec go i =
    if i > len - ln then Buffer.add_substring buf cmd i (len - i)
    else if String.sub cmd i ln = needle then begin
      Buffer.add_string buf needle;
      let j = ref (i + ln) in
      while !j < len && is_name_char cmd.[!j] do incr j done;
      let name = String.sub cmd (i + ln) (!j - i - ln) in
      Buffer.add_string buf
        (match Hashtbl.find_opt table name with Some p -> p | None -> name);
      go !j
    end else begin
      Buffer.add_char buf cmd.[i];
      go (i + 1)
    end
  in
  go 0;
  Buffer.contents buf

let finalize (files : (string * string list) list)
  : (string * string list) list =
  if not (enabled ()) then files
  else begin
    List.iter (fun (n, _) ->
      if not (Hashtbl.mem table n) then
        match cont_path n, yield_path n with
        | Some p, _ | None, Some p -> register n p
        | None, None -> ())
      files;
    (* MCAML_YIELD_UNWIND continuations ([<parent>__s<N>], [__k<N>],
       [__w<N>]); parents may be conts, registered just above. *)
    List.iter (fun (n, _) ->
      if not (Hashtbl.mem table n) then
        match Yield_unwind.private_suffix n with
        | Some (parent, c) when Hashtbl.mem table parent ->
            register n (Hashtbl.find table parent ^ "/" ^ c)
        | _ ->
            failwith
              (Printf.sprintf
                 "internal error: no nested-layout path for file '%s'" n))
      files;
    let seen : (string, string) Hashtbl.t = Hashtbl.create 256 in
    List.map (fun (n, cmds) ->
      let p = Hashtbl.find table n in
      (match Hashtbl.find_opt seen p with
       | Some other ->
           failwith
             (Printf.sprintf
                "internal error: files '%s' and '%s' both nest to '%s'"
                other n p)
       | None -> Hashtbl.add seen p n);
      (p, List.map rewrite_cmd cmds)) files
  end
