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

(* Forget the line map, file name and error attribution (language
   server re-analysis in one process). *)
let reset () : unit =
  line_map := [||];
  default_file := "<stdin>";
  current := None;
  last_exn := None
