(* string_gen.ml — commands for the string operations of the CFG. *)
open Str_op

(* Can text be waiting for its newline anywhere in the program? Set by
   main.ml before any code is generated. *)
let held = ref false

let commands dest op : string list =
  let a = function V v -> String_rt.Slot v | K k -> String_rt.Const k in
  let d = Option.value dest ~default:"$arr_result" in
  let piece = function
    | Text t -> String_rt.Text t
    | Hole (h, x) ->
        let x = a x in
        Hole (match h with
          | Str -> Str x | Int -> Int x | Chr -> Chr x | Bool -> Bool x) in
  let fail n = Assertion.command n in
  match op with
  | Length s -> String_rt.length d (a s)
  | Equal (x, y) -> String_rt.equal d (a x) (a y)
  | Differ (x, y) -> String_rt.not_equal d (a x) (a y)
  | Compare (x, y) -> String_rt.compare d (a x) (a y)
  | Get (n, s, i) -> String_rt.nth ~fail:(fail n) d (a s) (a i)
  | Sub (n, s, i, l) -> String_rt.sub ~fail:(fail n) d (a s) (a i) (a l)
  | Make (n, l, c) -> String_rt.make ~fail:(fail n) d (a l) (a c)
  | Chr (n, c) -> String_rt.char_of_int ~fail:(fail n) d (a c)
  | To_int s -> String_rt.to_int d (a s)
  | Parsed -> [ Codegen_helpers.cmd_score_copy d "$ok" ]
  | Join [ Hole (Int, x) ] -> String_rt.of_int d (a x)
  | Join [ Hole (Chr, x) ] -> String_rt.of_char d (a x)
  | Join ps -> String_rt.join d (List.map piece ps)
  | Print ps -> String_rt.print ~may_be_open:!held (List.map piece ps)
  | Flush -> if !held then String_rt.flush else []

let () =
  Cost.string_cost := fun op ->
    String_rt.quietly (fun () -> String_rt.price (commands (Some "$r0") op))
