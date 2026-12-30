(* str_op.ml — string operations in kexpr and the CFG, and the program's
   literals.

   A string is the index of a heap cell. The literals have cells of their
   own (`__globals_init` and every heap reset put them there), numbered as
   knormal meets them from [first] on: before them are the top-level arrays
   of storage.ml. So a literal is an integer constant and every pass treats
   it as one. *)

type arg = V of string | K of int         (* a vreg, a constant *)

type hole = Str | Int | Chr | Bool

type piece = Text of string | Hole of hole * arg

type t =
  | Length of arg
  | Equal of arg * arg
  | Differ of arg * arg
  | Compare of arg * arg                  (* -1, 0 or 1 *)
  (* The int is the N of the `__assert<N>` a failure runs. *)
  | Get of int * arg * arg
  | Sub of int * arg * arg * arg
  | Make of int * arg * arg
  | Chr of int * arg
  | To_int of arg                         (* sets $ok .. *)
  | Parsed                                (* .. which this reads right after *)
  | Join of piece list
  | Print of piece list
  | Flush

let map_args f op =
  let piece = function Hole (h, a) -> Hole (h, f a) | p -> p in
  match op with
  | Length a -> Length (f a)
  | Equal (a, b) -> Equal (f a, f b)
  | Differ (a, b) -> Differ (f a, f b)
  | Compare (a, b) -> Compare (f a, f b)
  | Get (n, a, b) -> Get (n, f a, f b)
  | Sub (n, a, b, c) -> Sub (n, f a, f b, f c)
  | Make (n, a, b) -> Make (n, f a, f b)
  | Chr (n, a) -> Chr (n, f a)
  | To_int a -> To_int (f a)
  | Parsed | Flush -> op
  | Join ps -> Join (List.map piece ps)
  | Print ps -> Print (List.map piece ps)

let map_vregs f = map_args (function V v -> V (f v) | a -> a)

let vregs op =
  let acc = ref [] in
  ignore (map_vregs (fun v -> acc := v :: !acc; v) op);
  List.rev !acc

(* Has no effect but its result: may be dropped with it. *)
let is_pure = function
  | Length _ | Equal _ | Differ _ | Compare _ | Join _ -> true
  | Get _ | Sub _ | Make _ | Chr _ | To_int _ | Parsed | Print _ | Flush -> false

let allocates = function
  | Sub _ | Make _ | Join _ -> true
  | _ -> false

(* Can printing these pieces leave text waiting for its newline? *)
let leaves_open pieces =
  let rec go = function
    | [] -> false
    | Hole _ :: _ -> true
    | Text "" :: before -> go before
    | Text t :: _ -> t.[String.length t - 1] <> '\n' in
  go (List.rev pieces)

let to_string op =
  let arg = function V v -> v | K k -> string_of_int k in
  let args name l = name ^ "(" ^ String.concat ", " (List.map arg l) ^ ")" in
  let pieces name ps =
    name ^ "(" ^ String.concat ", " (List.map (function
      | Text t -> Printf.sprintf "%S" t
      | Hole (h, a) ->
          (match h with Str -> "%s " | Int -> "%d " | Chr -> "%c " | Bool -> "%b ")
          ^ arg a) ps) ^ ")" in
  match op with
  | Length a -> args "length" [ a ]
  | Equal (a, b) -> args "equal" [ a; b ]
  | Differ (a, b) -> args "differ" [ a; b ]
  | Compare (a, b) -> args "compare" [ a; b ]
  | Get (_, a, b) -> args "get" [ a; b ]
  | Sub (_, a, b, c) -> args "sub" [ a; b; c ]
  | Make (_, a, b) -> args "make" [ a; b ]
  | Chr (_, a) -> args "chr" [ a ]
  | To_int a -> args "to_int" [ a ]
  | Parsed -> "parsed"
  | Join ps -> pieces "join" ps
  | Print ps -> pieces "print" ps
  | Flush -> "flush"

(* ---- literals ---- *)

let numbers : (string, int) Hashtbl.t = Hashtbl.create 16
let texts : (int, string) Hashtbl.t = Hashtbl.create 16

let first = ref 0

let literal s =
  match Hashtbl.find_opt numbers s with
  | Some k -> k
  | None ->
      let k = !first + Hashtbl.length numbers in
      Hashtbl.add numbers s k;
      Hashtbl.add texts k s;
      k

let text k = Hashtbl.find_opt texts k

let literals () =
  List.init (Hashtbl.length texts) (fun i -> Hashtbl.find texts (!first + i))

let reset () = first := 0; Hashtbl.reset numbers; Hashtbl.reset texts

(* Move the literals up by [n] cells. *)
let start_at n =
  let old = literals () in
  reset ();
  first := n;
  List.iter (fun s -> ignore (literal s)) old

(* ---- constant operands ---- *)

let utf8 c =
  let b = Buffer.create 2 in
  Buffer.add_utf_8_uchar b (Uchar.of_int c);
  Buffer.contents b

(* Every character is one UTF-16 unit with a fixed code. *)
let is_ascii = String.for_all (fun c -> c < '\128')

(* What [op] gives, where its operands say so: the same as at run time. *)
let fold (op : t) : [ `Const of int | `Copy of arg | `Op of t ] =
  let piece = function
    | Hole (Str, K k) as p ->
        (match text k with Some s -> Text s | None -> p)
    | Hole (Int, K n) -> Text (string_of_int n)
    | Hole (Bool, K n) -> Text (if n = 1 then "true" else "false")
    | Hole (Chr, K c) when c >= 0 && c < 256 -> Text (utf8 c)
    | p -> p in
  let rec merge = function
    | Text "" :: r -> merge r
    | Text a :: r ->
        (match merge r with
         | Text b :: r -> Text (a ^ b) :: r
         | r -> Text a :: r)
    | p :: r -> p :: merge r
    | [] -> [] in
  let simplify ps = merge (List.map piece ps) in
  let lit k = match text k with Some s when is_ascii s -> Some s | _ -> None in
  match op with
  | Join ps ->
      (match simplify ps with
       | [] -> `Const (literal "")
       | [ Text t ] -> `Const (literal t)
       | [ Hole (Str, a) ] -> `Copy a
       | ps -> `Op (Join ps))
  | Print ps -> `Op (Print (simplify ps))
  | Length (K k) when lit k <> None ->
      `Const (String.length (Option.get (lit k)))
  | Equal (K a, K b) when text a <> None && text b <> None ->
      `Const (Bool.to_int (a = b))
  | Differ (K a, K b) when text a <> None && text b <> None ->
      `Const (Bool.to_int (a <> b))
  | Compare (K a, K b) when lit a <> None && lit b <> None ->
      `Const (compare (lit a) (lit b))
  | Get (_, K k, K i)
    when (match lit k with Some s -> i >= 0 && i < String.length s | _ -> false) ->
      `Const (Char.code (Option.get (lit k)).[i])
  | Sub (_, K k, K i, K n)
    when (match lit k with
          | Some s -> i >= 0 && n >= 0 && i + n <= String.length s
          | _ -> false) ->
      `Const (literal (String.sub (Option.get (lit k)) i n))
  | Make (_, K n, K c) when n >= 0 && n <= 64 && c >= 0 && c < 256 ->
      `Const (literal (String.concat "" (List.init n (fun _ -> utf8 c))))
  | Chr (_, K c) when c >= 0 && c < 256 -> `Const c
  | op -> `Op op
