(* Source locations for diagnostics.

   A location is (file, line, col), resolved from a lexer position
   through the [include] line map: [Source_include.expand_with_map]
   splices included files into one text before lexing, so the lexer's
   line N is a line of the CONCATENATED text. [set_line_map] installs
   the table that maps it back to the file and line the user wrote.

   Error attribution: passes walking the AST enter every [Loc] node
   through [with_loc]. When an exception propagates out, the INNERMOST
   [with_loc] records (exception value, its location); outer ones see
   the same value already recorded and leave it. The driver's handler
   asks [loc_of_exn e]. Matching is by PHYSICAL identity of the
   exception value — every [raise (Error m)] / [failwith m] allocates a
   fresh one — so an error raised and recovered from earlier (for_lift's
   degraded typing oracle catches Typing.Error) can never lend its
   location to a later error, even one with the same constant message.
   No raise site needs to know about locations, and messages and
   control flow are unchanged. *)

type t = { file : string; line : int; col : int }

let none = { file = ""; line = 0; col = 0 }

let line_map : (string * int) array ref = ref [||]
let default_file = ref "<stdin>"

let set_line_map (m : (string * int) array) : unit = line_map := m
let set_default_file (f : string) : unit = default_file := f

let of_lexpos (p : Lexing.position) : t =
  let col = p.Lexing.pos_cnum - p.Lexing.pos_bol + 1 in
  let l = p.Lexing.pos_lnum in
  if l >= 1 && l <= Array.length !line_map then
    let (file, line) = (!line_map).(l - 1) in
    { file; line; col }
  else { file = !default_file; line = l; col }

let to_string (l : t) : string =
  Printf.sprintf "%s:%d:%d" l.file l.line l.col

let current : t option ref = ref None

(* (exception value, innermost location it propagated out of). *)
let last_exn : (exn * t) option ref = ref None

let with_loc (l : t) (f : unit -> 'a) : 'a =
  let saved = !current in
  current := Some l;
  match f () with
  | v -> current := saved; v
  | exception e ->
      (* Grab the backtrace before running anything else, then re-raise
         with it so OCAMLRUNPARAM=b still shows the real origin. *)
      let bt = Printexc.get_raw_backtrace () in
      current := saved;
      (* Innermost Loc sees the exception first; outer ones leave it. *)
      (match !last_exn with
       | Some (e', _) when e' == e -> ()
       | _ -> last_exn := Some (e, l));
      Printexc.raise_with_backtrace e bt

(* ---- positions of names -------------------------------------------------

   Value atoms carry no [Ast.Loc] (dozens of shape matches look at bare
   [Var]s), so a name's position is kept beside the AST: the string an
   ID or STRING token carries is the very object the parser stores in
   the tree, so a table keyed by PHYSICAL identity (bucketed by content,
   since the GC moves strings) recovers it. alpha gives every renamed
   use its own copy of the new name and registers it here. Diagnostics
   only: no pass may branch on it. *)
let names : (string, (string * t) list) Hashtbl.t = Hashtbl.create 256

let note_name (s : string) (l : t) : unit =
  let prev = try Hashtbl.find names s with Not_found -> [] in
  Hashtbl.replace names s ((s, l) :: prev)

let loc_of_name (s : string) : t option =
  match Hashtbl.find_opt names s with
  | None -> None
  | Some l -> Option.map snd (List.find_opt (fun (s', _) -> s' == s) l)

(* A use of [src] renamed to [name]: a fresh string at [src]'s position. *)
let rename_use ~(src : string) (name : string) : string =
  match loc_of_name src with
  | None -> name
  | Some l ->
      let s = Bytes.to_string (Bytes.of_string name) in
      note_name s l;
      s

let forget_names ~keep : unit =
  Hashtbl.filter_map_inplace (fun s l -> if keep s then Some l else None) names

(* [with_loc] at a name's own position, looked up only if [f] raises. *)
let at_name (s : string) (f : unit -> 'a) : 'a =
  match f () with
  | v -> v
  | exception e ->
      let bt = Printexc.get_raw_backtrace () in
      (match !last_exn with
       | Some (e', _) when e' == e -> ()
       | _ ->
           (match loc_of_name s with
            | Some l -> last_exn := Some (e, l)
            | None -> ()));
      Printexc.raise_with_backtrace e bt

(* Positions for errors found after lowering, where no AST is left to
   point at: keyed by whatever name survives (an alpha-unique binder, a
   function). *)
let sites : (string, t) Hashtbl.t = Hashtbl.create 16

let note_site (key : string) (l : t option) : unit =
  match l with
  | Some l when not (Hashtbl.mem sites key) -> Hashtbl.replace sites key l
  | _ -> ()

let at_site (key : string) (f : unit -> 'a) : 'a =
  match Hashtbl.find_opt sites key with
  | Some l -> with_loc l f
  | None -> f ()

let keep_last_exn (f : unit -> 'a) : 'a =
  let saved = !last_exn in
  let restore () = last_exn := saved in
  match f () with
  | v -> restore (); v
  | exception e -> restore (); raise e

let loc_of_exn (e : exn) : t option =
  match !last_exn with
  | Some (e', l) when e' == e -> Some l
  | _ -> None

(* MCAML_DEBUG_INFO=1: knormal emits a KMark at each new source line,
   which travels through the CFG as IMark and is emitted by codegen as a
   `# file:line` comment. Off by default, so default builds never contain
   a marker. Debug builds must equal default builds once the comment
   lines are removed (verify_canary.py checks it): markers must never
   change an optimization decision. *)
let debug_info : bool = Sys.getenv_opt "MCAML_DEBUG_INFO" = Some "1"

(* Diagnostics: map compiler-internal names back to what the user wrote.
   [user_var "b_2" = "b"]: alpha appends exactly one [_N] to every
   binder, so stripping one is exact. *)
let user_var (n : string) : string =
  match String.rindex_opt n '_' with
  | Some i when i > 0 && i < String.length n - 1
                && String.for_all (fun c -> c >= '0' && c <= '9')
                     (String.sub n (i + 1) (String.length n - i - 1)) ->
      String.sub n 0 i
  | _ -> n

(* Provenance of compiler-made functions, recorded where each is
   minted: for_lift's [__for]/[__lam] helpers ([Lifted], from the def
   whose body they were cut out of), monomorphize's and closure_spec's
   specialized clones ([Clone], from the function they copy). Names are
   never parsed, so a user function whose name contains "__" is shown
   as written. *)
type derivation = Lifted | Clone

let derived_from : (string, string * derivation) Hashtbl.t =
  Hashtbl.create 32

let register_derived ~(derived : string) ~(from : string)
    (kind : derivation) : unit =
  Hashtbl.replace derived_from derived (from, kind)

let rec user_fun (n : string) : string =
  match Hashtbl.find_opt derived_from n with
  | Some (p, _) -> user_fun p
  | None -> n

let rec is_lifted (n : string) : bool =
  match Hashtbl.find_opt derived_from n with
  | Some (_, Lifted) -> true
  | Some (p, Clone) -> is_lifted p
  | None -> false

(* Source order of two locations, for sorting diagnostics: position in
   the include-expanded text (so an included file's errors sort where
   the include line is), then column. *)
let compare (a : t) (b : t) : int =
  let key l =
    let m = !line_map in
    let n = Array.length m in
    let rec find i =
      if i >= n then l.line - 1
      else if m.(i) = (l.file, l.line) then i
      else find (i + 1)
    in
    (find 0, l.col)
  in
  Stdlib.compare (key a) (key b)

(* Forget the line map, file name and error attribution (language
   server re-analysis in one process). *)
let reset () : unit =
  line_map := [||];
  default_file := "<stdin>";
  current := None;
  last_exn := None;
  Hashtbl.reset names;
  Hashtbl.reset sites;
  Hashtbl.reset derived_from
