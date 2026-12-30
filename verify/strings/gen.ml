(* gen.exe OUTDIR: string_rt.ml's operations as functions w_<op>, for
   fuzz.py. Operands: strings $a $b, numbers $i $j, char $c, bool $t;
   result: $d. A failed check sets $failed. prices.txt has every
   function's price; shapes.txt lists the joins and prints as
   `name TAB pieces`, a piece being %a %b %i %j %c %t %0 or =<hex>. *)
open String_rt

let a = Slot "$a" and b = Slot "$b" and i = Slot "$i"
and j = Slot "$j" and c = Slot "$c" and t = Slot "$t"

let fail k = "return run function mcaml:fail_" ^ k

let ops =
  [ "len", length "$d" a;
    "eq", equal "$d" a b;
    "neq", not_equal "$d" a b;
    "cmp", compare "$d" a b;
    "nth", nth ~fail:(fail "nth") "$d" a i;
    "nth0", nth ~fail:(fail "nth") "$d" a (Const 0);
    "sub", sub ~fail:(fail "sub") "$d" a i j;
    "sub12", sub ~fail:(fail "sub") "$d" a (Const 1) (Const 2);
    "ofchar", of_char "$d" c;
    "make", make ~fail:(fail "make") "$d" i c;
    "chr", char_of_int ~fail:(fail "chr") "$d" i;
    "ofint", of_int "$d" i;
    "toint", to_int "$d" a;
    "eqlit",
    Codegen_helpers.cmd_cell_copy "$a" @ equal_text "$d" "a\"b\\ run $(b)" ]

let s x = Hole (Str x)
let nasty = "function mcaml:w_len run if\\u \"$(h0)\" $r1 é😀'"

let joins =
  [ [ s a; s b ];
    [ s a; s a; s b ];
    [ Text "x="; s a; Text ", y="; s b; Text "\n" ];
    [ Text nasty; s b; Text "\\" ];
    [ s a; Text "\""; s b; Text "'"; Hole (Int i); Text "$" ];
    [ Hole (Int i); Text ":"; Hole (Int j) ];
    [ Hole (Chr c); s a; Hole (Bool t); Hole (Chr c) ];
    [ Hole (Bool (Const 1)); Hole (Int (Const (-7))); s (Const 0) ];
    List.concat (List.init 10 (fun _ -> [ s a; Text "\\\""; s b ]));
    [ Text nasty ]; [] ]

let prints =
  [ [ s a; Text "\n" ];
    [ Text nasty; s b; Text ": "; Hole (Int i); Text "\n" ];
    [ Hole (Int i); Text " "; Hole (Chr c); Text "\n"; Hole (Bool t); s a;
      Hole (Int j); Hole (Chr c); Text "tail" ];
    [ Text "a\nb\n" ];
    [ Text "open "; Hole (Int i) ];
    [ Text "\n" ] ]

let rec piece = function
  | Text t -> "=" ^ String.concat "" (List.map (fun ch ->
      Printf.sprintf "%02x" (Char.code ch)) (List.of_seq (String.to_seq t)))
  | Hole (Str (Const _)) -> "%0"
  | Hole (Int (Const n)) -> piece (Text (string_of_int n))
  | Hole (Bool (Const n)) -> piece (Text (if n = 0 then "false" else "true"))
  | Hole (Str (Slot x) | Int (Slot x) | Chr (Slot x) | Bool (Slot x)) ->
      "%" ^ String.sub x 1 1
  | Hole (Chr (Const _)) -> assert false


let () =
  let dir = Sys.argv.(1) in
  let write n lines =
    let ch = open_out_bin (Filename.concat dir n) in
    List.iter (fun l -> output_string ch (l ^ "\n")) lines;
    close_out ch in
  let file (n, lines) = write (n ^ ".mcfunction") lines in
  let prices = ref [] in
  let priced (n, l) =
    file (n, l);
    prices := Printf.sprintf "%s\t%d" n (price l) :: !prices in
  List.iter (fun (n, l) -> priced ("w_" ^ n, l)) ops;
  let shapes = ref [] in
  let shaped kind f = List.iteri (fun k ps ->
    let n = Printf.sprintf "w_%s%d" kind k in
    priced (n, f ps);
    shapes := (n ^ "\t" ^ String.concat " " (List.map piece ps)) :: !shapes) in
  shaped "join" (join "$d") joins;
  shaped "print" (print ~may_be_open:true) prints;
  file ("w_flush", flush);
  List.iter (fun (n, k) ->
    file ("fail_" ^ n, failure_body ~held:true ~where:"demo.ml:12" k
            ~stop:[ "scoreboard players set $failed vars 1"; "return 1" ]))
    [ "nth", Nth; "sub", Sub; "make", Make; "chr", Chr_range ];
  List.iter (fun s -> ignore (Str_op.literal s)) [ nasty; "" ];
  let cells = literal_cells () in
  let restore = Codegen_helpers.restore_pool cells in
  file (init_file, init () @ (Codegen_helpers.keep_cells cells :: restore));
  file ("w_reset", restore);
  List.iter file (files ~budget:(Some "$budget"));
  write "prices.txt" (List.rev !prices);
  write "shapes.txt" (List.rev !shapes)
