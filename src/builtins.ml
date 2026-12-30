(* builtins.ml — the string, char and printing functions the compiler
   supplies: names, numbers of arguments, printf formats.

   Inside the compiler they go by their full OCaml names, `String.length`,
   `Stdlib.print_int`. The plain names of Stdlib are the user's to define:
   partial_app.ml, which knows what the program defines, turns the others
   into `Stdlib.<name>`. A function that can fail is `<name>@<N>`, N being
   its `__assert<N>` file (assertion.ml); desugar.ml adds it while the
   call's position is known. *)

type hole = Str_op.hole = Str | Int | Chr | Bool

type piece =
  | Text of string
  | Hole of hole
  | Flush                                   (* %! *)

(* Full name, number of arguments. `print_newline ()` passes none. *)
let arities =
  [ "String.length", 1; "String.get", 2; "String.sub", 3; "String.make", 2;
    "String.cat", 2; "String.equal", 2; "String.compare", 2;
    "Char.code", 1; "Char.chr", 1;
    "Stdlib.compare", 2; "Stdlib.string_of_int", 1;
    "Stdlib.string_of_bool", 1; "Stdlib.int_of_string_opt", 1;
    "Stdlib.print_string", 1; "Stdlib.print_endline", 1;
    "Stdlib.print_int", 1; "Stdlib.print_char", 1;
    "Stdlib.print_newline", 0; "Stdlib.flush", 0 ]

let failing =
  [ "String.get", String_rt.Nth; "String.sub", String_rt.Sub;
    "String.make", String_rt.Make; "Char.chr", String_rt.Chr_range ]

(* [f] without its failure number, and the number. *)
let base f =
  match String.index_opt f '@' with
  | Some i when i > 0 -> String.sub f 0 i
  | _ -> f

let site f =
  match String.index_opt f '@' with
  | Some i when i > 0 ->
      int_of_string (String.sub f (i + 1) (String.length f - i - 1))
  | _ -> failwith ("internal error: no failure site for " ^ f)

let arity f = List.assoc_opt (base f) arities

(* As the user writes it. *)
let shown f =
  let f = base f in
  if String.starts_with ~prefix:"Stdlib." f
  then String.sub f 7 (String.length f - 7) else f

let is_dotted f = String.contains f '.'

(* The full name of the plain name [f]. *)
let full f =
  let g = "Stdlib." ^ f in
  if List.mem_assoc g arities then Some g else None

let print_format = "Printf.printf"
let string_format = "Printf.sprintf"
let is_format f = f = print_format || f = string_format

(* The pieces of a printf format, or what is wrong with it. *)
let parse_format (s : string) : piece list =
  let n = String.length s in
  let b = Buffer.create n in
  let text rest =
    let t = Buffer.contents b in
    Buffer.clear b;
    if t = "" then rest else Text t :: rest in
  let rec go i acc =
    if i >= n then List.rev (text acc)
    else if s.[i] <> '%' then (Buffer.add_char b s.[i]; go (i + 1) acc)
    else if i + 1 >= n then
      failwith "the format ends in `%`: a percent sign is written `%%`"
    else
      let hole h = go (i + 2) (Hole h :: text acc) in
      match s.[i + 1] with
      | '%' -> Buffer.add_char b '%'; go (i + 2) acc
      | 'd' | 'i' -> hole Int
      | 's' -> hole Str
      | 'c' -> hole Chr
      | 'b' | 'B' -> hole Bool
      | '!' -> go (i + 2) (Flush :: text acc)
      | c ->
          failwith (Printf.sprintf
            "`%%%c` is not supported in a format: use %%d, %%s, %%c, %%b, \
             %%%% or %%!, without a width" c) in
  go 0 []

let holes ps = List.filter_map (function Hole h -> Some h | _ -> None) ps

let hole_typ = function
  | Str -> Ast.TString | Int -> Ast.TInt | Chr -> Ast.TChar | Bool -> Ast.TBool

let hole_letter = function Str -> 's' | Int -> 'd' | Chr -> 'c' | Bool -> 'b'
